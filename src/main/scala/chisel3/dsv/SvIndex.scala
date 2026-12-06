// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters._

trait SvExport { this: SvModule => }

trait SvModuleFactory {
  def moduleName: String
  def targetClass: String
  def create(): SvModule
}

final class SvIndexEntry private[dsv] (
  val moduleName: String,
  val targetClass: String,
  val factoryClass: String,
  loader: ClassLoader
) {
  val fullName: String = targetClass.take(targetClass.lastIndexOf('.') + 1) + moduleName

  private lazy val factory = {
    val f = SvIndex.loadFactory(factoryClass, loader)
    require(f.targetClass == targetClass && f.moduleName == moduleName, s"Stale DSV index for $factoryClass")
    f
  }

  def create(): SvModule = factory.create()
}

final class SvIndex private (entries: Vector[SvIndexEntry]) {
  val modules: Vector[SvIndexEntry] = entries.filter(_.factoryClass.endsWith(SvIndex.ExportSuffix)).sortBy(_.fullName)
  private val contracts = entries.filter(_.factoryClass.endsWith(SvIndex.ContractSuffix)).groupBy(_.targetClass)
  private val fpvTargets = entries.filter(_.factoryClass.endsWith(SvIndex.FpvTargetSuffix)).groupBy(_.targetClass)
  private lazy val exported = modules.iterator.map(_.targetClass).toSet

  def contractsOf(dut: Class[_ <: SvModule]): Seq[SvIndexEntry] =
    contracts.getOrElse(dut.getName, Vector.empty)

  def fpvTargetsOf(dut: Class[_ <: SvModule]): Seq[SvIndexEntry] =
    fpvTargets.getOrElse(dut.getName, Vector.empty)

  def hasContracts(entry: SvIndexEntry): Boolean = contracts.contains(entry.targetClass)
  def hasFpvTargets(entry: SvIndexEntry): Boolean = fpvTargets.contains(entry.targetClass)

  private[dsv] def validateFpvDut(dut: String): Unit = {
    require(exported(dut), s"SvFpvTarget for $dut requires a registered SvExport")
    require(contracts.contains(dut),
      s"SvFpvTarget for $dut requires a direct SvContract, SvE2EContract or SvUnprovenContract")
  }

  def fpvModules: Vector[SvIndexEntry] = {
    fpvTargets.keysIterator.foreach(validateFpvDut)
    modules.filter(hasFpvTargets)
  }

  def select(names: Seq[String]): Seq[SvIndexEntry] = {
    if (names.isEmpty) modules
    else names.flatMap { key =>
      val matches = modules.filter(m => m.moduleName == key || m.fullName == key)
      require(matches.nonEmpty, s"Unknown SV module '$key'")
      require(matches.size == 1, s"Ambiguous SV module '$key': " + matches.map(_.fullName).mkString(", "))
      matches
    }.distinct
  }
}

object SvIndex {
  private val Resource = "META-INF/chisel3/dsv/factories.idx"
  private val ContractSuffix = "DsvContractFactory"
  private val ExportSuffix = "DsvExportFactory"
  private val FpvTargetSuffix = "DsvFpvTargetFactory"
  private val FactorySuffixes = Seq(ExportSuffix, ContractSuffix, FpvTargetSuffix)

  private[dsv] def loadFactory(name: String, loader: ClassLoader): SvModuleFactory =
    loader.loadClass(name).asSubclass(classOf[SvModuleFactory]).getConstructor().newInstance()

  def defaultLoader: ClassLoader = Option(Thread.currentThread.getContextClassLoader).getOrElse(getClass.getClassLoader)

  def load(loader: ClassLoader = defaultLoader): SvIndex = {
    val lines = loader.getResources(Resource).asScala.flatMap { url =>
      val connection = url.openConnection()
      connection.setUseCaches(false)
      val in = scala.io.Source.fromInputStream(connection.getInputStream, "UTF-8")
      try in.getLines().toVector
      finally in.close()
    }.toVector.distinct.sorted
    val entries = lines.map { line =>
      line.split("\t", -1) match {
        case Array(name, target, factory) if FactorySuffixes.exists(factory.endsWith) =>
          new SvIndexEntry(DsvContext.identifier(name), target, factory, loader)
        case _ => throw new IllegalArgumentException(s"Invalid DSV index entry: $line")
      }
    }
    new SvIndex(entries)
  }

  /** Rebuild the current compilation's index, including after incremental deletion or renaming. */
  def main(args: Array[String]): Unit = {
    require(args.length == 2, "Usage: SvIndex <compiled-classes> <resource-directory>")
    val root = Paths.get(args(0))
    val file = Paths.get(args(1)).resolve(Resource)
    val paths = Files.walk(root)
    val rows = try paths.iterator.asScala.filter { p =>
      val name = p.getFileName.toString
      FactorySuffixes.exists(suffix => name.endsWith(suffix + ".class"))
    }.map { path =>
      val cls = root.relativize(path).iterator.asScala.mkString(".").stripSuffix(".class")
      val factory = loadFactory(cls, defaultLoader)
      DsvContext.identifier(factory.moduleName) + "\t" + factory.targetClass + "\t" + cls + "\n"
    }.toVector.sorted
    finally paths.close()
    Files.createDirectories(file.getParent)
    Files.write(file, rows.mkString.getBytes(UTF_8))
    ()
  }
}
