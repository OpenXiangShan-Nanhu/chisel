// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv.verif

import chisel3.dsv._
import scala.language.implicitConversions

/** A contract-local signed 32-bit four-state SystemVerilog integer. */
final class SvInteger private[verif] () extends SvLeaf(Some(svInt(32))) {
  override private[dsv] def integerResult = true
}

object SvInteger {
  def apply(): SvInteger = contract("SvInteger").declare(new SvInteger, "wire")
}

/** A signed 32-bit two-state SystemVerilog int input. */
object SvInt {
  def apply(): SvFn.Type = SvFn.Type.int
}

/** Inline SV with references kept as expressions until contract port and parameter discovery.
  * A single interpolation, e.g. `sv"$req"`, is shorthand for `sv"return $req;"`.
  */
final class SvCode private[verif] (context: StringContext, args: Seq[SvExpr]) {
  private[dsv] def render(expr: SvExpr => String): String = {
    val code = if (args.size == 1 && context.parts.forall(_.trim.isEmpty)) s"return ${expr(args.head)};"
    else context.raw(args.map(expr): _*).trim
    require(code.nonEmpty, "SvFunction body cannot be empty")
    code
  }
}

/** A function-local formal parameter named from the Scala lambda. */
final class SvArgument private[verif] (
  private[dsv] val tpe: SvFn.Type,
  scope: SvBlock,
  index: Int
) extends SvExpr(null, Some(tpe.width)) {
  override private[dsv] def autoWire = false
  private[dsv] def name: String = scope.name(this, s"arg$index")
  override private[dsv] def form: SvExpr.Node = SvExpr.Atom(() => name)
}

/** An automatic SV function. The Scala val supplies the function name. */
final class SvFunction private[verif] (
  private[dsv] val returns: SvFn.Type,
  private[dsv] val inputs: Seq[SvArgument],
  private[dsv] val code: SvCode,
  scope: SvBlock
) extends SvNamed {
  private[dsv] def name: String = scope.name(this, "ref_fn")

  def apply(args: SvExpr*): SvExpr = {
    require(DsvContext.module.block.sees(scope), "SvFunction is out of scope")
    require(args.size == inputs.size, s"SvFunction expects ${inputs.size} arguments, got ${args.size}")
    new SvExpr(SvExpr.Invoke(() => name, args), Some(returns.width)) {
      override private[dsv] def integerResult: Boolean = returns.signed && returns.dimension.isEmpty
      override private[dsv] def signedResult: Boolean = returns.signed
    }
  }
}

/** Pure automatic functions for contracts. A width argument denotes an unsigned packed input. */
object SvFn {
  final class Type private[verif] (
    private[dsv] val base: String,
    private[dsv] val dimension: Option[SvIntExpr],
    private[verif] val signed: Boolean
  ) {
    dimension.foreach(w => require(w.constant.forall(_ > 0), "SvFn requires a positive width"))
    private[verif] def width: SvIntExpr = dimension.getOrElse(svInt(if (signed) 32 else 1))
  }

  object Type {
    private[verif] val int = new Type("int", None, signed = true)
    private[verif] val integer = new Type("integer", None, signed = true)
    implicit def fromInteger(data: SvInteger): Type = {
      require(data.unbound, "SvFn requires a fresh input type")
      integer
    }
    private[verif] val bool = new Type("logic", None, signed = false)
    implicit def fromWidth(width: SvIntExpr): Type = new Type("logic", Some(width), signed = false)
    implicit def fromInt(width: Int): Type = fromWidth(svInt(width))
    implicit def fromPacked(data: SvPacked): Type = {
      require(data.unbound, "SvFn requires a fresh input type")
      if (data.packed.isEmpty) bool else fromWidth(data.totalWidth)
    }
  }

  /** SV `function automatic int`. */
  val int = new Signature(Type.int)
  /** SV `function automatic integer` preserves X and Z. */
  val integer = new Signature(Type.integer)
  /** SV `function automatic logic`. */
  val bool = new Signature(Type.bool)
  /** SV `function automatic logic [width-1:0]`. */
  def bits(width: SvIntExpr): Signature = new Signature(Type.fromWidth(width))
  /** SV `function automatic logic signed [width-1:0]`. */
  def signed(width: SvIntExpr): Signature = new Signature(new Type("logic signed", Some(width), signed = true))

  final class Signature private[verif] (result: Type) {
    def apply(a: => Type)(body: SvArgument => SvCode): SvFunction =
      define(Seq(a))(args => body(args.head))

    def apply(a: => Type, b: => Type)(body: (SvArgument, SvArgument) => SvCode): SvFunction =
      define(Seq(a, b))(args => body(args.head, args(1)))

    def apply(a: => Type, b: => Type, c: => Type)(body: (SvArgument, SvArgument, SvArgument) => SvCode): SvFunction =
      define(Seq(a, b, c))(args => body(args.head, args(1), args(2)))

    def define(types: => Seq[Type])(body: Seq[SvArgument] => SvCode): SvFunction = {
      val owner = contract("SvFunction")
      owner.requireConcurrent("SvFunction")
      val outer = owner.block
      val reserved = owner.ports.iterator.map(_.name).toSet ++ owner.root.declaredNames
      val local = new SvBlock(reserved ++ outer.declaredNames, Some(outer))
      val inputs = owner.inMode(DsvContext.TypeCapture)(types).zipWithIndex.map {
        case (tpe, index) => new SvArgument(tpe, local, index)
      }
      val fn = new SvFunction(result, inputs, body(inputs), outer)
      outer.statements += SvStmt.Function(fn)
      fn
    }
  }
}
