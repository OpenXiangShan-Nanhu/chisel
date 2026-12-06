// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.internal.plugin.ChiselPlugin
import java.io.File
import org.scalatest.funsuite.AnyFunSuite
import scala.reflect.internal.util.BatchSourceFile
import scala.tools.nsc.{Global, Settings}
import scala.tools.nsc.reporters.StoreReporter

class DsvCompileSpec extends AnyFunSuite {
  test("the plugin rejects unsupported SV constructor parameters and incompatible contract markers") {
    // ScalaTest's macro only runs the typer. The DSV checks run in the following phase.
    val settings = new Settings
    settings.classpath.value = Seq(classOf[Option[_]], classOf[chisel3.Module], classOf[SvModule])
      .map(c => new File(c.getProtectionDomain.getCodeSource.getLocation.toURI)).mkString(File.pathSeparator)
    settings.stopAfter.value = List("chiselDSV")
    val reporter = new StoreReporter(settings)
    val compiler = new Global(settings, reporter) {
      override protected def loadRoughPluginsList() = List(new ChiselPlugin(this))
    }
    def assertDoesNotCompile(code: String, message: String): Unit = {
      reporter.reset()
      val source = new BatchSourceFile("Bad.scala", s"package example\nimport chisel3.dsv._\n$code")
      new compiler.Run().compileSources(List(source))
      val errors = reporter.infos.filter(_.severity == reporter.ERROR).map(_.msg)
      assert(errors.exists(_.contains(message)), s"$code produced $errors")
    }

    assertDoesNotCompile("class Missing(W: SvIntParam) extends SvModule", "W must have a default value")
    assertDoesNotCompile("class Mutable(var E: SvBoolParam = true) extends SvModule", "E cannot be a var")
    assertDoesNotCompile(
      """class Parent(val W: SvIntParam = 1) extends SvModule
        |class Child(override val W: SvIntParam = 2) extends Parent(W)""".stripMargin,
      "W cannot be an override"
    )
    assertDoesNotCompile("case class Product(W: SvIntParam = 1) extends SvModule", "case classes")
    assertDoesNotCompile("class PlainInt(W: SvIntParam = 1)", "require an SvModule subclass")
    assertDoesNotCompile("class PlainBool(E: SvBoolParam = true)", "require an SvModule subclass")
    assertDoesNotCompile("class Bounded[T <: SvIntParam](W: T)", "require an SvModule subclass")
    assertDoesNotCompile("class MissingBits(P: SvBitsParam) extends SvModule", "P must have a default value")
    assertDoesNotCompile("class MutableBits(var P: SvBitsParam = 0.svb(8)) extends SvModule", "P cannot be a var")
    assertDoesNotCompile(
      """class ParentBits(val P: SvBitsParam = 0.svb(8)) extends SvModule
        |class ChildBits(override val P: SvBitsParam = 1.svb(8)) extends ParentBits(P)""".stripMargin,
      "P cannot be an override"
    )
    assertDoesNotCompile("case class BitsProduct(P: SvBitsParam = 0.svb(8)) extends SvModule", "case classes")
    assertDoesNotCompile("class PlainBits(P: SvBitsParam = 0.svb(8))", "require an SvModule subclass")
    assertDoesNotCompile(
      "class Dut extends SvModule\nclass Both extends Dut with SvUnprovenContract with SvE2EContract",
      "SvUnprovenContract cannot be combined with SvE2EContract"
    )
    assertDoesNotCompile(
      "class Dut extends SvModule\nclass Both extends Dut with SvFpvTarget with SvUnprovenContract",
      "SvFpvTarget cannot be combined"
    )
  }
}
