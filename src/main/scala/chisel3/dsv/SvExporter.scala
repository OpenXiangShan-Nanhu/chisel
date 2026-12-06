// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.RawModule
import chisel3.internal.Builder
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
  private[dsv] def checkSame(before: SvSource, after: SvSource): Unit =
    require(before.fileName == after.fileName && before.text == after.text, s"Conflicting SV definitions for ${after.moduleName}")

  private[dsv] def collect(
    roots:   Seq[SvModule],
    emitted: collection.Map[String, SvSource] = Map.empty,
    dedup:   DsvContext.ContentDedup = new DsvContext.ContentDedup
  ): Seq[SvSource] = {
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
        if (module.isInstanceOf[SvExtModule]) {
          require(!isNameUsed(name), s"Conflicting SV definitions for $name")
          external += name
        } else if (module.hasDsvContent) {
          module.dependencies.foreach(visit(_, active :+ name))
          module.resolveSource(dedup, pending, isNameUsed).foreach(add)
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

  private def write(dir: Path, sources: Seq[SvSource]): Unit = {
    val filelist = dir.resolve("filelist.f")
    val names = sources.map(_.fileName)
    val paths = names.map { name =>
      val path = dir.resolve(name)
      require(path.getFileName.toString == name && name != "." && name != ".." && path != filelist,
        s"Invalid SV export filename: $name")
      path
    }
    val previous = if (Files.exists(filelist)) Files.readAllLines(filelist, UTF_8).asScala.toVector else Vector.empty
    Files.createDirectories(dir)
    sources.zip(paths).foreach { case (src, path) => Files.write(path, src.text.getBytes(UTF_8)) }
    previous.filter(n => n.matches("[A-Za-z_][A-Za-z0-9_$]*\\.s?v") && !names.contains(n)).foreach { n =>
      Files.deleteIfExists(dir.resolve(n))
    }
    Files.write(filelist, names.map(_ + "\n").mkString.getBytes(UTF_8))
    ()
  }

  def exportToDir(dir: Path, gen: => SvModule): Unit = write(dir, emit(gen))
  def exportAllToDir(dir: Path): Unit = write(dir, emitAll(SvRegistry.registered))

  /** Export an explicit set of roots in dependency-first order without modifying the registry. */
  def exportAllToDir(dir: Path, factories: Seq[() => SvModule]): Seq[SvSource] = {
    val sources = emitAll(factories)
    write(dir, sources)
    sources
  }
}
