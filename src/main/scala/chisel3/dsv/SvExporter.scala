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
  private[chisel3] val enableContractMacro = "DSV_ENABLE_CONTRACT"
  private object DefaultIndex extends BuilderContextCache.Key[SvIndex]
  private final class Contracts(val index: SvIndex, val fpv: Boolean) {
    val sources = mutable.LinkedHashMap.empty[String, SvRenderer.ContractSources]
    val e2e = mutable.HashSet.empty[String]
    val roots = mutable.HashSet.empty[String]
    val frontier = mutable.LinkedHashSet.empty[String]
    val fpvParams = mutable.LinkedHashSet.empty[String]
  }
  private val collecting = new scala.util.DynamicVariable[Option[Contracts]](None)

  // The DUT may already be closed when its inline source is requested.
  private def construct(entry: SvIndexEntry): SvModule =
    Builder.State.guard(Builder.State.default.copy(currentModule = None, blockStack = Nil)) {
      DsvContext.construct(entry.create())
    }

  private def renderContract(dut: SvModule, entry: SvIndexEntry, fpv: Boolean): Option[SvRenderer.ContractSources] = {
    val target = dut.defName
    val contract = construct(entry) match {
      case c: SvContract if c.getClass.getSuperclass == dut.getClass => c
      case _ => throw new IllegalArgumentException(s"Invalid contract factory ${entry.factoryClass} for $target")
    }
    val suffix = entry.moduleName.stripPrefix(dut.desiredName)
    val name = DsvContext.identifier(if (suffix == entry.moduleName) target + "_" + suffix else target + suffix)
    val rendered = contract.renderContract(target, name, fpv)
    for (source <- rendered; contracts <- collecting.value) {
      if (contracts.fpv && source.e2e) contracts.e2e += target
      contracts.sources.get(name) match {
        case Some(previous) => require(previous == source, s"Conflicting DSV contract name: $name")
        case None           => contracts.sources(name) = source
      }
    }
    rendered
  }

  private def collectFpvParams(dut: SvModule, contracts: Contracts): Unit = {
    val targets = contracts.index.fpvTargetsOf(dut.getClass)
    require(targets.nonEmpty, s"FPV root ${dut.defName} requires an SvFpvTarget")
    contracts.index.validateFpvDut(dut.getClass.getName)
    targets.foreach { entry =>
      val target = construct(entry) match {
        case t: SvFpvTarget if t.getClass.getSuperclass == dut.getClass => t
        case _ => throw new IllegalArgumentException(s"Invalid FPV target factory ${entry.factoryClass} for ${dut.defName}")
      }
      target.fpvParamConfigs.foreach(config => contracts.fpvParams += fpvParamLine(dut, config))
    }
  }

  private def fpvParamLine(dut: SvModule, config: Map[String, Any]): String = {
    if (config.isEmpty) return "default"
    config.keysIterator.foreach { name =>
      require(dut.parameters.exists(_.name == name), s"Unknown FPV parameter ${dut.defName}.$name")
    }
    val assignments = for {
      p <- dut.parameters.iterator
      value <- config.get(p.name)
    } yield {
      val rendered = (p, value) match {
        case (_: SvBoolParam.Registered, b: Boolean) => Some(if (b) "1" else "0")
        case (_: SvBoolParam.Registered, n: Int) if n == 0 || n == 1 => Some(n.toString)
        case (_: SvIntParam.Registered, n: Int) => Some(n.toString)
        case (_: SvIntParam.Registered, n: BigInt) => Some(n.toString)
        case (_: SvBitsParam.Registered, n: Int) if n >= 0 => Some(n.toString)
        case (bits: SvBitsParam.Registered, n: BigInt) if n >= 0 =>
          if (n.bitLength <= 31) Some(n.toString)
          else Some(SvBitsParam.sizedLiteral(bits.width.value.getOrElse(BigInt(n.bitLength)), n))
        case (_: SvBitsParam.Registered, s: String) => Some(s)
        case (_: SvBitsParam.Registered, e: SvExpr) if SvExpr.isConstant(e) =>
          // FPV assignments are space-separated, so keep a concatenation in one token.
          Some(SvRenderer.expr(e).replace(", ", ","))
        case _ => None
      }
      require(rendered.exists(s => s.nonEmpty && !s.exists(_.isWhitespace)),
        s"Invalid FPV value for ${p.dataType} ${dut.defName}.${p.name}: $value")
      s"${p.name}=${rendered.get}"
    }
    assignments.mkString(" ")
  }

  def withContracts[T](dir: Path, index: SvIndex)(body: => T): T =
    withContracts(dir, index, fpv = false)(body)

  /** Collect verification files separately, including modules instantiated during Chisel elaboration. */
  def withContracts[T](dir: Path, index: SvIndex = SvIndex.load(), fpv: Boolean = false)(body: => T): T =
    withContractSources(dir, index, fpv)(body)._1

  private[chisel3] def withContractSources[T](dir: Path, index: SvIndex)(body: => T): (T, Seq[String]) =
    withContractSources(dir, index, fpv = false)(body)

  private[chisel3] def withContractSources[T](
    dir: Path, index: SvIndex = SvIndex.load(), fpv: Boolean = false
  )(body: => T): (T, Seq[String]) = {
    val contracts = new Contracts(index, fpv)
    val result = collecting.withValue(Some(contracts))(body)
    val paths = write(dir, contracts.sources.valuesIterator.map(_.definition).toVector, "contract")
    if (fpv) {
      val frontier = contracts.frontier.iterator.filterNot(contracts.roots)
      Files.write(dir.resolve("bbox.list"), frontier.map(_ + "\n").mkString.getBytes(UTF_8))
      Files.write(dir.resolve("fpv_params.list"), contracts.fpvParams.asJava, UTF_8)
    }
    (result, paths.map(_.toString))
  }

  def exportIndexed(dir: Path, names: Seq[String], index: SvIndex): Seq[SvSource] =
    exportIndexed(dir, names, index, "")

  def exportIndexed(dir: Path, names: Seq[String], index: SvIndex, sourceDir: String): Seq[SvSource] =
    exportIndexed(dir, names, index, sourceDir, fpv = false)

  def exportIndexed(
    dir: Path,
    names: Seq[String] = Nil,
    index: SvIndex = SvIndex.load(),
    sourceDir: String = "",
    fpv: Boolean = false
  ): Seq[SvSource] = {
    val selected = index.select(names)
    require(selected.nonEmpty, "No DSV modules found. Compile with the Chisel plugin and include the SvIndex resources.")
    withContracts(dir, index, fpv) {
      exportAllToDir(dir, selected.map(entry => () => entry.create()), sourceDir)
    }
  }

  private[dsv] def checkSame(before: SvSource, after: SvSource): Unit =
    require(before.fileName == after.fileName && before.text == after.text, s"Conflicting SV definitions for ${after.moduleName}")

  private[dsv] def collect(
    roots:   Seq[SvModule],
    emitted: collection.Map[String, SvSource] = Map.empty,
    dedup:   DsvContext.ContentDedup = new DsvContext.ContentDedup,
    fpv:     Boolean = false
  ): Seq[SvSource] = {
    val renderFpv = fpv || collecting.value.exists(_.fpv)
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
        require(!module.isInstanceOf[SvFpvTarget], s"Cannot emit SvFpvTarget ${module.getClass.getName} as SystemVerilog")
        module.validateSourceMode()
        module.validateParams()
        if (module.isInstanceOf[SvContract]) {
          val contract = module.asInstanceOf[SvModule with SvContract]
          val name = DsvContext.identifier(module.defName.stripSuffix(module.desiredName) + contract.getClass.getSimpleName)
          contract.renderContract(module.defName, name, renderFpv).foreach(source => add(source.definition))
        } else if (module.isInstanceOf[SvExtModule]) {
          require(!isNameUsed(name), s"Conflicting SV definitions for $name")
          external += name
        } else if (module.hasDsvContent) {
          module.dependencies.foreach(visit(_, active :+ name))
          val entries = index.contractsOf(module.getClass)
          module.resolveSource(dedup, pending, isNameUsed, entries, renderFpv) {
            val contracts = entries.flatMap(renderContract(module, _, renderFpv))
            require(contracts.map(_.definition.moduleName).distinct.size == contracts.size,
              s"Duplicate contract for ${module.defName}")
            SvRenderer.source(module, contracts, renderFpv)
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
    collecting.value.filter(_.fpv).foreach { contracts =>
      // Walk after deduplication so every instance has its resolved definition name.
      def descend(module: SvModule): Unit = module.dependencies.foreach { child =>
        if (contracts.e2e(child.defName)) contracts.frontier += child.defName
        else descend(child)
      }
      contracts.roots ++= roots.map(_.defName)
      roots.foreach(descend)
      roots.foreach(collectFpvParams(_, contracts))
    }
    dedup ++= pending
    sources.values.toVector
  }

  private def emitAll(factories: Seq[() => SvModule], fpv: Boolean = false): Seq[SvSource] = {
    val prefixes = Builder.getModulePrefixStack
    var sources = Seq.empty[SvSource]
    ChiselStage.elaborate(new RawModule {
      Builder.setModulePrefixStack(prefixes)
      sources = collect(factories.map(f => DsvContext.construct(f())), fpv = fpv)
    })
    sources
  }

  /** Elaborate the definition and return its sources in dependency-first order. */
  def emit(gen: => SvModule): Seq[SvSource] = emit(gen, fpv = false)
  def emit(gen: => SvModule, fpv: Boolean): Seq[SvSource] = emitAll(Seq(() => gen), fpv)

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
