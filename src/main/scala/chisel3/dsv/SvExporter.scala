// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.RawModule
import chisel3.internal.{Builder, BuilderContextCache}
import circt.stage.ChiselStage
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.jdk.CollectionConverters._

/** A standalone SystemVerilog module source. */
final case class SvSource(moduleName: String, text: String, file: Option[String] = None) {
  def fileName: String = file.getOrElse(s"$moduleName.sv")
}

object SvRegistry {
  private val factories = mutable.LinkedHashSet.empty[() => SvModule]
  def register(factory: () => SvModule): Unit = synchronized { factories += factory; () }
  def clear(): Unit = synchronized { factories.clear() }
  private[dsv] def registered: Seq[() => SvModule] = synchronized { factories.toVector }
}

object SvExporter {
  private[chisel3] val autoBindMacro = "DSV_CONTRACT_AUTO_BIND"
  private object DefaultIndex extends BuilderContextCache.Key[SvIndex]
  private final class Contracts(val index: SvIndex) {
    val sources = mutable.LinkedHashMap.empty[String, SvRenderer.ContractSources]
  }
  private val collecting = new scala.util.DynamicVariable[Option[Contracts]](None)

  private def renderContract(dut: SvModule, entry: SvIndexEntry): SvRenderer.ContractSources = {
    val target = dut.defName
    // The DUT may already be closed when its inline source is requested.
    val contract = Builder.State.guard(Builder.State.default.copy(currentModule = None, blockStack = Nil)) {
      DsvContext.construct(entry.create())
    } match {
      case c: SvContract if c.getClass.getSuperclass == dut.getClass => c
      case _ => throw new IllegalArgumentException(s"Invalid contract factory ${entry.factoryClass} for $target")
    }
    val suffix = entry.moduleName.stripPrefix(dut.desiredName)
    val name = DsvContext.identifier(if (suffix == entry.moduleName) target + "_" + suffix else target + suffix)
    val source = contract.renderContract(target, name)
    collecting.value.foreach { contracts =>
      contracts.sources.get(name) match {
        case Some(previous) => require(previous == source, s"Conflicting DSV contract name: $name")
        case None           => contracts.sources(name) = source
      }
    }
    source
  }

  /** Collect verification files separately, including modules instantiated during Chisel elaboration. */
  def withContracts[T](dir: Path, index: SvIndex = SvIndex.load())(body: => T): T =
    withContractSources(dir, index)(body)._1

  private[chisel3] def withContractSources[T](dir: Path, index: SvIndex = SvIndex.load())(body: => T): (T, Seq[String]) = {
    val contracts = new Contracts(index)
    val result = collecting.withValue(Some(contracts))(body)
    val sources = contracts.sources.values.toVector
    val paths = write(dir, sources.map(_.definition), "contract")
    write(dir, sources.map(_.binding), "bind")
    (result, paths.map(_.toString))
  }

  def exportIndexed(dir: Path, names: Seq[String], index: SvIndex, sourceDir: String): Seq[SvSource] = {
    val selected = index.select(names)
    require(selected.nonEmpty, "No DSV modules found. Compile with the Chisel plugin and include the SvIndex resources.")
    withContractSources(dir, index) {
      exportAllToDir(dir, selected.map(entry => () => entry.create()), sourceDir)
    }._1
  }

  def exportIndexed(dir: Path, names: Seq[String] = Nil, index: SvIndex = SvIndex.load()): Seq[SvSource] =
    exportIndexed(dir, names, index, "")

  private[dsv] def checkSame(before: SvSource, after: SvSource): Unit =
    require(before.fileName == after.fileName && before.text == after.text, s"Conflicting SV definitions for ${after.moduleName}")

  private[dsv] def collect(
    roots:   Seq[SvModule],
    emitted: collection.Map[String, SvSource] = Map.empty,
    dedup:   DsvContext.ContentDedup = new DsvContext.ContentDedup
  ): Seq[SvSource] = {
    lazy val index = collecting.value.map(_.index).getOrElse {
      Builder.contextCache.getOrElseUpdate(DefaultIndex, SvIndex.load())
    }
    val external = DsvContext.externalNames
    val sources = mutable.LinkedHashMap.empty[String, SvSource]
    val visited = mutable.HashSet.empty[SvModule]
    val pending = new DsvContext.ContentDedup
    def add(source: SvSource): Unit = {
      require(!external(source.moduleName), s"Conflicting SV definitions for ${source.moduleName}")
      emitted.get(source.moduleName).foreach(checkSame(_, source))
      sources.get(source.moduleName) match {
        case Some(previous) => checkSame(previous, source)
        case None           => sources(source.moduleName) = source
      }
    }
    // Assigned names and filenames are either in this closure or already emitted in the circuit.
    def isNameUsed(name: String): Boolean = {
      val fileName = s"$name.sv"
      sources.contains(name) || emitted.contains(name) ||
      sources.values.exists(_.fileName == fileName) || emitted.values.exists(_.fileName == fileName)
    }
    def visit(module: SvModule, active: Vector[String]): Unit = {
      val name = module.defName
      require(!active.contains(name), s"Cyclic SV dependency: ${(active :+ name).mkString(" -> ")}")
      if (visited.add(module)) {
        module.validateSourceMode()
        module.validateParams()
        if (module.isInstanceOf[SvContract]) {
          val contract = module.asInstanceOf[SvModule with SvContract]
          val name = DsvContext.identifier(module.defName.stripSuffix(module.desiredName) + contract.getClass.getSimpleName)
          add(contract.renderContract(module.defName, name).definition)
        } else if (module.isInstanceOf[SvExtModule]) {
          require(!isNameUsed(name), s"Conflicting SV definitions for $name")
          external += name
        } else if (module.hasDsvContent) {
          module.dependencies.foreach(visit(_, active :+ name))
          val entries = index.contractsOf(module.getClass)
          module.resolveSource(dedup, pending, isNameUsed, entries) {
            val contracts = entries.map(renderContract(module, _))
            require(contracts.map(_.definition.moduleName).distinct.size == contracts.size,
              s"Duplicate contract for ${module.defName}")
            SvRenderer.source(module, contracts)
          }.foreach(add)
        } else {
          module.inlineSources.foreach { case (fileName, text) =>
            val moduleName = if (fileName.endsWith(".sv")) fileName.stripSuffix(".sv") else fileName.stripSuffix(".v")
            add(SvSource(moduleName, text, Some(fileName)))
          }
        }
      }
    }
    roots.foreach(visit(_, Vector.empty))
    dedup ++= pending
    sources.values.toVector
  }

  private def emitAll(factories: Seq[() => SvModule]): Seq[SvSource] = {
    val prefixes = Builder.getModulePrefixStack
    var sources = Seq.empty[SvSource]
    ChiselStage.elaborate(new RawModule {
      Builder.setModulePrefixStack(prefixes)
      sources = collect(factories.map(f => DsvContext.construct(f())))
    })
    sources
  }

  /** Elaborate the definition and return its sources in dependency-first order. */
  def emit(gen: => SvModule): Seq[SvSource] = emitAll(Seq(() => gen))

  private def write(base: Path, sources: Seq[SvSource], kind: String = "", sourceDir: String = ""): Seq[Path] = {
    require(sourceDir.isEmpty || sourceDir.matches("[A-Za-z_][A-Za-z0-9_]*"), s"Invalid source directory '$sourceDir'")
    val dir = if (kind.isEmpty && sourceDir.nonEmpty) base.resolve(sourceDir) else base.resolve(kind)
    val prefix = if (kind.isEmpty && sourceDir.nonEmpty) sourceDir + "/" else if (kind.isEmpty) "" else kind + "/"
    val filelist = base.resolve(if (kind.isEmpty) "filelist.f" else kind + ".f")
    val names = sources.map(_.fileName)
    val paths = names.map { name =>
      val path = dir.resolve(name)
      require(path.getFileName.toString == name && name != "." && name != ".." && path != filelist,
        s"Invalid SV export filename: $name")
      path
    }
    val previous = if (Files.exists(filelist)) {
      Files.readAllLines(filelist, UTF_8).asScala.toVector.filter(_.startsWith(prefix)).map(_.stripPrefix(prefix))
    } else Vector.empty
    Files.createDirectories(dir)
    sources.zip(paths).foreach { case (src, path) => Files.write(path, src.text.getBytes(UTF_8)) }
    previous.filter(n => n.matches("[A-Za-z_][A-Za-z0-9_$]*\\.s?v") && !names.contains(n)).foreach { n =>
      Files.deleteIfExists(dir.resolve(n))
    }
    Files.write(filelist, names.map(prefix + _ + "\n").mkString.getBytes(UTF_8))
    paths
  }

  def exportToDir(dir: Path, gen: => SvModule): Unit = write(dir, emit(gen))
  def exportAllToDir(dir: Path): Unit = write(dir, emitAll(SvRegistry.registered))

  /** Export an explicit set of roots in dependency-first order without modifying the registry. */
  def exportAllToDir(dir: Path, factories: Seq[() => SvModule]): Seq[SvSource] = {
    val sources = emitAll(factories)
    write(dir, sources)
    sources
  }

  private[chisel3] def exportAllToDir(dir: Path, factories: Seq[() => SvModule], sourceDir: String): Seq[SvSource] = {
    val sources = emitAll(factories)
    write(dir, sources, sourceDir = sourceDir)
    sources
  }
}
