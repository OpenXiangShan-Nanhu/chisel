// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import scala.collection.mutable.ArrayBuffer

sealed trait SvStmt
private[dsv] object SvStmt {
  case object NewLine extends SvStmt
  final case class FpvOnly(statements: Seq[SvStmt]) extends SvStmt
  final case class Decl(signal: SvLeaf) extends SvStmt
  final case class NamedWire(expr: SvExpr) extends SvStmt
  final case class LocalParam(ref: SvExpr, data: Option[SvPacked], init: SvExpr) extends SvStmt
  final case class Assign(lhs: SvExpr, rhs: SvExpr, kind: String) extends SvStmt
  final case class Process(kind: String, edges: Seq[SvEdge], block: SvBlock) extends SvStmt
  final case class Case(keyword: String, sel: SvExpr, prefix: String, branches: Seq[(Seq[SvExpr], SvBlock)],
    default: Option[SvBlock]) extends SvStmt
  final case class Loop(loop: SvLoopVar, begin: SvIntExpr, end: SvIntExpr, step: SvIntExpr,
    test: String, block: SvBlock, label: Option[String]) extends SvStmt
  final case class Function(fn: verif.SvFunction) extends SvStmt
  final case class Collection(ref: SvExpr, elem: SvPacked, key: Option[SvPacked]) extends SvStmt
  final case class InvokeStmt(call: SvExpr, discard: Boolean) extends SvStmt
  final case class Inline(text: String) extends SvStmt
  final case class ImmediateAssert(cond: SvExpr) extends SvStmt
  final case class Assert(cond: SvExpr, message: String, args: Seq[SvExpr] = Seq.empty) extends SvStmt
  final case class PropertyDef(name: String, body: SvProperty, clock: SvClock, reset: Option[SvExpr]) extends SvStmt
  final case class Property(kind: String, body: SvProperty, sampling: Option[(SvClock, Option[SvExpr])],
    label: Option[String]) extends SvStmt
  final case class Debug(task: String, code: Option[Int], message: String, args: Seq[SvExpr]) extends SvStmt
}

/** A procedural SystemVerilog case statement. */
object SvCase {
  sealed abstract class Prefix private[dsv] (private[dsv] val keyword: String)
  case object noPrefix extends Prefix("")
  case object unique extends Prefix("unique")
  case object priority extends Prefix("priority")

  def apply(sel: SvExpr, prefix: Prefix = noPrefix)(body: => Unit): Unit =
    DsvContext.module.caseStatement("SvCase", "case", sel, prefix.keyword)(body)
}

/** A procedural SystemVerilog casez statement. */
object SvCaseZ {
  sealed abstract class Prefix private[dsv] (private[dsv] val keyword: String)
  case object noPrefix extends Prefix("")
  case object unique extends Prefix("unique")
  case object priority extends Prefix("priority")

  def apply(sel: SvExpr, prefix: Prefix = noPrefix)(body: => Unit): Unit =
    DsvContext.module.caseStatement("SvCaseZ", "casez", sel, prefix.keyword)(body)
}

final class SvInstance private[dsv] (private[dsv] val module: SvModule, private[dsv] val scope: SvBlock)
    extends SvStmt with SvNamed {
  private[dsv] val connections = scala.collection.mutable.HashMap.empty[SvLeaf, SvExpr]
  private[dsv] def name: String = scope.name(this, "u_" + module.desiredName)

  private lazy val localParams = module.root.statements.collect {
    case SvStmt.LocalParam(ref, None, init) => ref -> init
  }.toMap

  // Shared nets and parameter overrides are rendered in the parent's scope.
  private[dsv] def portWidth(width: SvIntExpr): SvIntExpr = {
    import SvExpr._
    def expand(e: SvExpr): SvExpr = e match {
      case p: SvParameter if e._parent.contains(module) => p.input
      case _ if localParams.contains(e) => expand(localParams(e))
      case _ => e.form match {
        case Binary(op, x, y) => new SvExpr(Binary(op, expand(x), expand(y)), None)
        case Unary(op, x) => new SvExpr(Unary(op, expand(x)), None)
        case Call(fn, x, depth) => new SvExpr(Call(fn, expand(x), depth), None)
        case Mux(c, x, y) => new SvExpr(Mux(expand(c), expand(x), expand(y)), None)
        case _ => e
      }
    }
    expand(width) match {
      case w: SvIntExpr => w
      case e =>
        // A parent parameter can have a Scala value while remaining symbolic in SV.
        val constant = if (isConstant(e)) width.value else None
        constant.fold(new SvIntExpr(e.form, () => width.value, None))(SvIntExpr.literal)
    }
  }
}

/** An SV if/else chain, elaborated as generate branches outside procedural blocks. */
final class SvIf private[dsv] (owner: SvModule, cond: SvExpr, label: String)(body: => Unit) extends SvStmt {
  private val parent = owner.block
  private[dsv] val procedural = owner.procedural
  private[dsv] val branches = ArrayBuffer.empty[(Option[SvExpr], Option[String], SvBlock)]
  private def add(cond: Option[SvExpr], label: String)(body: => Unit): Unit = {
    require(owner.block eq parent, "Branches must extend the if in its original scope")
    require(!branches.lastOption.exists(_._1.isEmpty), "Branch after SvElse")
    val name = if (procedural) None else Some(owner.label("if", label))
    branches += ((cond, name, owner.capture(body)))
  }
  add(Some(cond), label)(body)
  parent.statements += this

  def SvElif(cond: SvExpr, label: String = "")(body: => Unit): this.type = {
    add(Some(cond), label)(body)
    this
  }
  def SvElse(body: => Any): Unit = add(None, "") { val _ = body }
  def SvElse(label: String)(body: => Unit): Unit = add(None, label)(body)
}

/** An SV preprocessor conditional. Its branches retain the surrounding statement mode. */
final class SvIfDef private[dsv] (owner: SvModule, private[dsv] val defined: Boolean, macroName: String)(body: => Unit)
    extends SvStmt {
  private val parent = owner.block
  private[dsv] val branches = ArrayBuffer.empty[(Option[String], SvBlock)]
  private def add(name: Option[String])(body: => Unit): Unit = {
    require(owner.block eq parent, "Branches must extend the directive in its original scope")
    require(!branches.lastOption.exists(_._1.isEmpty), "Directive after SvElse")
    branches += ((name.map(DsvContext.identifier), owner.capture(body)))
  }
  add(Some(macroName))(body)
  parent.statements += this

  def SvElif(name: String)(body: => Unit): this.type = {
    add(Some(name))(body)
    this
  }
  def SvElse(body: => Unit): Unit = add(None)(body)
}
