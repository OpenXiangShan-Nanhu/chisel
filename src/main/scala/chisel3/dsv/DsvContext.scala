// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.internal.{Builder, BuilderContextCache, HasId}
import scala.collection.mutable

private[dsv] object DsvContext {
  sealed trait Mode
  case object StatementMode extends Mode
  case object TypeCapture extends Mode
  case object PortCapture extends Mode
  final case class AlwaysMode(kind: String) extends Mode

  private object Sources extends BuilderContextCache.Key[mutable.LinkedHashMap[String, SvSource]]
  def sources: mutable.LinkedHashMap[String, SvSource] =
    Builder.contextCache.getOrElseUpdate(Sources, mutable.LinkedHashMap.empty[String, SvSource])

  private object ExternalNames extends BuilderContextCache.Key[mutable.HashSet[String]]
  def externalNames: mutable.HashSet[String] =
    Builder.contextCache.getOrElseUpdate(ExternalNames, mutable.HashSet.empty[String])

  // Keep distinct canonical texts in the same bucket if their digests collide.
  type ContentDedup = mutable.HashMap[(String, String, Seq[String], Boolean), Vector[(String, String)]]
  private object Dedup extends BuilderContextCache.Key[ContentDedup]
  def contentDedup: ContentDedup = Builder.contextCache.getOrElseUpdate(Dedup, new ContentDedup)

  def current: Option[SvModule] = Builder.currentModule.collect { case m: SvModule => m }
  def module: SvModule = current.getOrElse(throw new IllegalArgumentException("DSV statement outside SvModule"))

  private val detached = new scala.util.DynamicVariable(false)
  def standalone: Boolean = detached.value

  def construct[T <: SvModule](gen: => T): T = Builder.State.guard(Builder.State.save) {
    Builder.readyForModuleConstr = true
    detached.withValue(true)(gen)
  }

  def identifier(name: String): String = {
    require(name.matches("[A-Za-z_][A-Za-z0-9_$]*"), s"Invalid SV identifier: $name")
    name
  }
}

private[dsv] final class SvBlock(portNames: => Set[String], parent: Option[SvBlock] = None) {
  def sees(scope: SvBlock): Boolean = (this eq scope) || parent.exists(_.sees(scope))

  val statements = mutable.ArrayBuffer.empty[SvStmt]
  private val names = mutable.HashSet.empty[String]
  private val assigned = mutable.HashMap.empty[HasId, String]

  def declaredNames: Set[String] = names.toSet

  def reserve(name: String): Unit = {
    DsvContext.identifier(name)
    require(!portNames.contains(name) && names.add(name), s"Duplicate SV identifier: $name")
  }

  def name(id: HasId, fallback: => String): String = {
    SvRenderer.record(this, id)
    assigned.getOrElseUpdate(id, {
      val base = DsvContext.identifier(id.seedOpt.getOrElse(fallback))
      Iterator.from(0).map(i => if (i == 0) base else s"${base}_$i")
        .find(n => !portNames.contains(n) && names.add(n)).get
    })
  }
}

/** DSV names refer to inline SV, which has no FIRRTL targets. */
private[dsv] trait SvNamed extends HasId with chisel3.experimental.AffectsChiselName {
  override def toNamed: firrtl.annotations.Named = noTarget()
  override def toTarget: firrtl.annotations.IsMember = noTarget()
  override def toAbsoluteTarget: firrtl.annotations.IsMember = noTarget()
  private def noTarget(): Nothing = throw new UnsupportedOperationException("DSV expressions have no FIRRTL targets")
}
