// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import scala.language.implicitConversions
import SvExpr.{Atom, Cast, Literal, Node, literal}

private[dsv] trait SvParameter extends SvExpr {
  private val root = DsvContext.module.root
  final def name: String = root.name(this, "PARAM")
  override private[dsv] def form: Node = Atom(() => name)
  override private[dsv] def autoWire = false
  def input: SvExpr
  def instanceInput(expand: SvIntExpr => SvIntExpr): SvExpr = input
  def default: SvExpr
  def dataType: String
  def chiselParam: Option[chisel3.Param]
}

/** An unsigned packed SV parameter.
  *
  * Declare a width with `SvBitsParam(N * M, SvFill0)` or use a sized default such as `"hff".svb`.
  * Numeric arguments inherit the declared width at each instance.
  */
sealed class SvBitsParam private (
  node: Node,
  width: Option[SvIntExpr],
  evaluate: () => Option[BigInt],
  private[dsv] val unsizedBigInt: Option[BigInt] = None
) extends SvExpr(node, width) {
  override private[dsv] def autoWire = false

  /** The argument's unsigned value when known. Unknown bits and unevaluated expressions give None. */
  def getBigIntOpt: Option[BigInt] = evaluate()
  def getBigInt: BigInt = getBigIntOpt.getOrElse(
    throw new IllegalArgumentException("Symbolic or unknown SvBitsParam has no concrete value"))
  def getWidthExpr: SvIntExpr = widthExpr.getOrElse(
    throw new IllegalArgumentException("Unsized SvBitsParam has no width"))
}

object SvBitsParam {
  private def checkWidth(w: BigInt): Unit = require(w > 0, "SvBitsParam width must be positive")

  private def checkFit(w: BigInt, value: BigInt): Unit =
    require(value.bitLength <= w, s"SvBitsParam value $value does not fit in $w bits")

  private[dsv] def sizedLiteral(w: BigInt, value: BigInt): String = {
    checkWidth(w)
    checkFit(w, value)
    if (w == 1) s"1'b${value.toInt}" else s"${w}'h${value.toString(16)}"
  }

  def apply(width: SvIntExpr, value: Int): SvBitsParam = apply(width, BigInt(value))

  def apply(width: SvIntExpr, value: BigInt): SvBitsParam = {
    require(value >= 0, "SvBitsParam value must be unsigned")
    val node = width.constant match {
      case Some(w) => Literal(sizedLiteral(w, value), Some(value))
      case None if value == 0 => SvFill0.form
      case None =>
        // Size the operand before casting so SV cannot truncate it to a 32-bit integer.
        val bits = math.max(1, value.bitLength)
        Cast(width, literal(s"${bits}'h${value.toString(16)}", Some(svInt(bits)), Some(value)))
    }
    new SvBitsParam(node, Some(width), () => Some(value))
  }

  /** Concatenate unsigned values in MSB-first order, matching `SvCat` and SV `{...}`. */
  def concat(elemWidth: Int, values: Iterable[BigInt]): SvBitsParam = {
    checkWidth(elemWidth)
    val items = values.toVector
    require(items.nonEmpty, "SvBitsParam.concat requires at least one element")
    val partWidth = svInt(elemWidth)
    val parts = items.map(v => SvBitsParam(partWidth, v))
    val width = svBigInt(BigInt(elemWidth) * items.size)
    lazy val packed = items.foldLeft(BigInt(0))((acc, v) => (acc << elemWidth) | v)
    new SvBitsParam(SvExpr.Cat(parts, multiline = false), Some(width), () => Some(packed))
  }

  private def fromValue(width: Option[SvIntExpr], value: SvExpr): SvBitsParam = {
    val node = value.form
    val evaluate = (value, node) match {
      case (p: SvBitsParam, _) if p.widthExpr.isDefined => () => p.getBigIntOpt
      case (_, Literal("'1", _)) => () => allOnes(width)
      case (_, Literal(_, n)) => () => n
      case _ => () => None
    }
    new SvBitsParam(node, width, evaluate)
  }

  private def allOnes(width: Option[SvIntExpr]): Option[BigInt] =
    width.flatMap(_.value).filter(_ > 0).map(w => (BigInt(1) << w.toInt) - 1)

  def apply(width: SvIntExpr, value: SvExpr): SvBitsParam = {
    width.constant.foreach(checkWidth)
    fromValue(Some(width), value)
  }

  implicit def fromInt(value: Int): SvBitsParam = fromBigInt(BigInt(value))
  implicit def fromBigInt(value: BigInt): SvBitsParam = {
    require(value >= 0, "SvBitsParam value must be unsigned")
    new SvBitsParam(Literal(value.toString, Some(value)), None, () => Some(value), Some(value))
  }
  implicit def fromExpr(value: SvExpr): SvBitsParam = value match {
    case p: SvBitsParam => p
    case _ => fromValue(value.widthExpr, value)
  }

  private[dsv] final class Registered(arg: SvBitsParam, init: SvBitsParam)
      extends SvBitsParam(null, init.widthExpr, () => arg.getBigIntOpt) with SvParameter {
    require(init.widthExpr.isDefined,
      "SvBitsParam default requires a known width; use SvBitsParam(width, init) or a sized literal")
    val width: SvIntExpr = init.widthExpr.get
    width.value.foreach { w =>
      checkWidth(w)
      arg.unsizedBigInt.foreach(v => checkFit(w, v))
    }

    override def getBigIntOpt: Option[BigInt] = arg.form match {
      case Literal("'1", _) => allOnes(widthExpr)
      case _ => super.getBigIntOpt
    }

    override def dataType: String = s"logic [${SvRenderer.expr(width - 1)}:0]"
    override def default: SvExpr = init
    override def input: SvExpr = instanceInput(identity)
    override def instanceInput(expand: SvIntExpr => SvIntExpr): SvExpr =
      arg.unsizedBigInt.fold(arg)(v => SvBitsParam(expand(width), v))

    override def chiselParam: Option[chisel3.Param] = arg.unsizedBigInt match {
      case Some(v) => width.value.map(w => chisel3.RawParam(sizedLiteral(w, v)))
      case None if SvExpr.isConstant(arg) => Some(chisel3.RawParam(SvRenderer.expr(arg)))
      case None => None
    }
  }
}

/** Registration entry points used by the compiler plugin and explicit SvParam calls. */
object SvParameters {
  private def register[T <: SvParameter](ref: T, name: Option[String]): T = {
    name.foreach(n => ref.suggestName(n))
    DsvContext.module.addParam(ref)
    ref
  }

  def integer(arg: SvIntExpr, init: SvIntExpr, name: Option[String] = None): SvIntParam =
    register(new SvIntParam.Registered(arg, init), name)

  def bool(arg: SvBoolExpr, init: SvBoolExpr, name: Option[String] = None): SvBoolParam =
    register(new SvBoolParam.Registered(arg, init), name)

  def bits(arg: SvBitsParam, init: SvBitsParam, name: Option[String] = None): SvBitsParam =
    register(new SvBitsParam.Registered(arg, init), name)

  private[dsv] def localInt(init: SvIntExpr): SvIntExpr = {
    val owner = DsvContext.module
    owner.requireConcurrent("localparam")
    val block = owner.block
    val ref = new SvIntExpr(null, () => init.value, None) {
      override private[dsv] def form: Node = Atom(() => block.name(this, "LOCALPARAM"))
    }
    block.statements += SvStmt.LocalParam(ref, None, init)
    ref
  }

  private[dsv] def localPacked(gen: => SvPacked, init: SvExpr): SvExpr = {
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

