// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import SvExpr.{Atom, Node}

private[dsv] trait SvParameter extends SvNamed {
  def name: String
  def input: SvExpr
  def default: SvExpr
  def dataType: String
  def concrete: Option[BigInt]
}

private[dsv] object SvParameters {
  def integer(arg: SvIntArg, init: SvIntExpr): SvIntExpr = {
    val owner = DsvContext.module
    val ref = new SvIntExpr(null, () => arg.expression.value, None) with SvParameter {
      override private[dsv] def form: Node = Atom(() => name)
      def name = owner.root.name(this, "PARAM")
      def input = arg.expression
      def default = init
      def dataType = "integer"
      def concrete = value
    }
    owner.addParam(ref)
    ref
  }

  def bool(arg: SvBoolArg, init: SvBoolExpr): SvBoolExpr = {
    val owner = DsvContext.module
    val ref = new SvBoolExpr(null, () => arg.expression.value) with SvParameter {
      override private[dsv] def autoWire = false
      override private[dsv] def form: Node = Atom(() => name)
      def name = owner.root.name(this, "PARAM")
      def input = arg.expression
      def default = init
      def dataType = "bit"
      def concrete = value.map(x => if (x) BigInt(1) else BigInt(0))
    }
    owner.addParam(ref)
    ref
  }

  def localInt(init: SvIntExpr): SvIntExpr = {
    val owner = DsvContext.module
    owner.requireConcurrent("localparam")
    val block = owner.block
    val ref = new SvIntExpr(null, () => init.value, None) {
      override private[dsv] def form: Node = Atom(() => block.name(this, "LOCALPARAM"))
    }
    block.statements += SvStmt.LocalParam(ref, None, init)
    ref
  }

  def localPacked(gen: => SvPacked, init: SvExpr): SvExpr = {
    val owner = DsvContext.module
    owner.requireConcurrent("localparam")
    val data = owner.inMode(DsvContext.TypeCapture)(gen)
    val block = owner.block
    val ref = new SvExpr(null, data.widthExpr) {
      override private[dsv] def autoWire = false
      override private[dsv] def form: Node = Atom(() => block.name(this, "LOCALPARAM"))
    }
    block.statements += SvStmt.LocalParam(ref, Some(data), init)
    ref
  }
}

