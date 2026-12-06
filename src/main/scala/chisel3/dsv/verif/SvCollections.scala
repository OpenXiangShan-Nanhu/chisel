// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv.verif

import chisel3.dsv._

/** A contract-local SV collection. Mutations are ordered, blocking operations. */
sealed abstract class SvCollection private[verif] (elem: SvPacked, key: Option[SvPacked]) extends SvNamed {
  private val owner = contract("SV collection")
  owner.requireConcurrent("SV collection")
  private val scope = owner.block
  private def name = scope.name(this, if (key.isDefined) "assoc" else "queue")
  private val ref = new SvExpr(SvExpr.Atom(() => name), None)
  scope.statements += SvStmt.Collection(ref, elem, key)

  private def checkScope(): Unit =
    require(DsvContext.module.block.sees(scope), "SV collection is out of scope")

  protected final def method(op: String, args: Seq[SvExpr], width: Option[SvIntExpr]): SvExpr = {
    checkScope()
    new SvExpr(SvExpr.Invoke(() => s"$name.$op", args), width)
  }

  protected final def mutate(stmt: SvStmt): Unit = {
    checkScope()
    require(owner.mode == DsvContext.AlwaysMode("always") || owner.mode == DsvContext.AlwaysMode("initial"),
      "Collection updates require SvAlways or SvInitial")
    owner.block.statements += stmt
  }

  protected final def action(op: String, args: SvExpr*): Unit =
    mutate(SvStmt.InvokeStmt(method(op, args, None), discard = false))

  /** SV `q[i]` or `map[key]`. Guard with a size or membership check before reading. */
  final def apply(index: SvExpr): SvExpr = {
    checkScope()
    new SvExpr(SvExpr.Select(ref, index, None), elem.widthExpr)
  }

  /** SV `.size()`. */
  final def size: SvExpr = method("size", Nil, Some(svInt(32)))
  final def isEmpty: SvExpr = size === 0
  final def nonEmpty: SvExpr = size =/= 0

  /** SV `.delete()` removes all entries. */
  final def clear(): Unit = action("delete")
}

/** SV `logic [W-1:0] q[$]`. Inspect the front or back before removing it. */
final class SvQueue private (elem: SvPacked) extends SvCollection(elem, None) {
  def front: SvExpr = apply(0)
  def back: SvExpr = apply(SvExpr.literal("$", None))
  def pushFront(value: SvExpr): Unit = action("push_front", value)
  def pushBack(value: SvExpr): Unit = action("push_back", value)
  def popFront(): Unit = mutate(SvStmt.InvokeStmt(method("pop_front", Nil, None), discard = true))
  def popBack(): Unit = mutate(SvStmt.InvokeStmt(method("pop_back", Nil, None), discard = true))
}

object SvQueue {
  def apply(elem: => SvPacked): SvQueue = new SvQueue(packed(contract("SvQueue"), elem))
}

/** SV associative array `logic [W-1:0] map[logic [K-1:0]]`. */
final class SvAssoc private (key: SvPacked, value: SvPacked) extends SvCollection(value, Some(key)) {
  def exists(index: SvExpr): SvExpr = method("exists", Seq(index), SvExpr.oneBit)
  def put(index: SvExpr, data: SvExpr): Unit = mutate(SvStmt.Assign(apply(index), data, "="))
  def delete(index: SvExpr): Unit = action("delete", index)
}

object SvAssoc {
  def apply(key: => SvPacked, value: => SvPacked): SvAssoc = {
    val owner = contract("SvAssoc")
    new SvAssoc(packed(owner, key), packed(owner, value))
  }
}
