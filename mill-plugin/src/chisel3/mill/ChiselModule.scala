// SPDX-License-Identifier: Apache-2.0

package chisel3.mill

import _root_.mill.*
import _root_.mill.api.BuildCtx
import _root_.mill.scalalib.*

object ChiselModule extends ChiselVersions

trait ChiselModule extends ScalaModule {
  import ChiselModule.*

  final override def scalaVersion = ScalaVersion

  override def repositories = Seq((BuildCtx.workspaceRoot / "dep" / "maven").toNIO.toUri.toASCIIString) ++
    super.repositories()

  override def mvnDeps = super.mvnDeps() :+ mvn"org.chipsalliance::chisel:$ChiselVersion"

  override def scalacPluginMvnDeps =
    super.scalacPluginMvnDeps() :+ mvn"org.chipsalliance:::chisel-plugin:$ChiselVersion"

  override def scalacOptions = super.scalacOptions() ++ Seq("-Ymacro-annotations", "-language:reflectiveCalls")

  def dsvIndex = Task {
    val classes = compile().classes.path
    val cp = (classes +: compileClasspath().map(_.path)).mkString(java.io.File.pathSeparator)
    os.proc("java", "-cp", cp, "chisel3.dsv.SvIndex", classes, Task.dest).call()
    PathRef(Task.dest)
  }

  override def localClasspath = Task { super.localClasspath() :+ dsvIndex() }
}
