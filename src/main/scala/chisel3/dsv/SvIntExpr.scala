// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import scala.language.implicitConversions
import SvExpr._

/** An integer expression that can be symbolic in SV and concrete at a Chisel boundary. */
class SvIntExpr private[dsv] (node: Node, evaluate: () => Option[BigInt], private[dsv] val constant: Option[BigInt])
    extends SvExpr(node, None) {
  private[dsv] def value: Option[BigInt] = evaluate()
  private[dsv] def size: Int = {
    val n = value.getOrElse(throw new IllegalArgumentException("Symbolic size at Chisel boundary"))
    require(n.isValidInt && n > 0, s"Invalid SV size: $n")
    n.toInt
  }

  private def foldAdd(base: SvIntExpr, delta: BigInt): SvIntExpr =
    if (delta == 0) base
    else base.form match {
      case Binary("+", lhs: SvIntExpr, rhs: SvIntExpr) if rhs.constant.nonEmpty => foldAdd(lhs, rhs.constant.get + delta)
      case Binary("-", lhs: SvIntExpr, rhs: SvIntExpr) if rhs.constant.nonEmpty => foldAdd(lhs, delta - rhs.constant.get)
      case _ =>
        val (sym, mag) = if (delta > 0) ("+", delta) else ("-", -delta)
        new SvIntExpr(Binary(sym, base, SvIntExpr.literal(mag)), () => base.value.map(_ + delta), None)
    }

  private def op(symbol: String, rhs: SvIntExpr)(f: (BigInt, BigInt) => BigInt): SvIntExpr = {
    def combine(a: Option[BigInt], b: Option[BigInt]): Option[BigInt] = for (x <- a; y <- b) yield f(x, y)
    combine(constant, rhs.constant) match {
      case Some(n) => SvIntExpr.literal(n)
      case None => (symbol, constant, rhs.constant) match {
        case ("+", _, Some(c)) => foldAdd(this, c)
        case ("+", Some(c), _) if c == 0 => rhs
        case ("-", _, Some(c)) => foldAdd(this, -c)
        case ("*", _, Some(c)) if c == 1 => this
        case ("*", Some(c), _) if c == 1 => rhs
        case _ => new SvIntExpr(Binary(symbol, this, rhs), () => combine(value, rhs.value), None)
      }
    }
  }
  private def compare(symbol: String, rhs: SvIntExpr)(f: (BigInt, BigInt) => Boolean): SvBoolExpr =
    new SvBoolExpr(Binary(symbol, this, rhs), () => for (x <- value; y <- rhs.value) yield f(x, y))

  def +(rhs: SvIntExpr): SvIntExpr = op("+", rhs)(_ + _)
  def -(rhs: SvIntExpr): SvIntExpr = op("-", rhs)(_ - _)
  def *(rhs: SvIntExpr): SvIntExpr = op("*", rhs)(_ * _)
  def /(rhs: SvIntExpr): SvIntExpr = op("/", rhs)(_ / _)
  def %(rhs: SvIntExpr): SvIntExpr = op("%", rhs)(_ % _)
  def &(rhs: SvIntExpr): SvIntExpr = op("&", rhs)(_ & _)
  def |(rhs: SvIntExpr): SvIntExpr = op("|", rhs)(_ | _)
  def ^(rhs: SvIntExpr): SvIntExpr = op("^", rhs)(_ ^ _)
  def <<(rhs: SvIntExpr): SvIntExpr = op("<<", rhs)((x, y) => x << y.toInt)
  def >>(rhs: SvIntExpr): SvIntExpr = op(">>", rhs)((x, y) => x >> y.toInt)
  def ===(rhs: SvIntExpr): SvBoolExpr = compare("==", rhs)(_ == _)
  def =/=(rhs: SvIntExpr): SvBoolExpr = compare("!=", rhs)(_ != _)
  def <(rhs: SvIntExpr): SvBoolExpr = compare("<", rhs)(_ < _)
  def <=(rhs: SvIntExpr): SvBoolExpr = compare("<=", rhs)(_ <= _)
  def >(rhs: SvIntExpr): SvBoolExpr = compare(">", rhs)(_ > _)
  def >=(rhs: SvIntExpr): SvBoolExpr = compare(">=", rhs)(_ >= _)
  override def unary_- : SvIntExpr = constant.fold(new SvIntExpr(Unary("-", this), () => value.map(-_), None))(n => SvIntExpr.literal(-n))
  override def unary_~ : SvIntExpr = constant.fold(new SvIntExpr(Unary("~", this), () => value.map(~_), None))(n => SvIntExpr.literal(~n))
}

private[dsv] object SvIntExpr {
  def literal(n: BigInt): SvIntExpr = new SvIntExpr(Literal(n.toString), () => Some(n), Some(n))
}

/** An integer SV parameter. Its Scala value is the argument supplied to this instance. */
sealed class SvIntParam private[dsv] (node: Node, evaluate: () => Option[BigInt], constant: Option[BigInt])
    extends SvIntExpr(node, evaluate, constant) {
  def getBigIntOpt: Option[BigInt] = value
  def getBigInt: BigInt = value.getOrElse(throw new IllegalArgumentException("Symbolic SvIntParam has no concrete value"))

  /** None for symbolic values and for integers outside the Scala Int range. */
  def getValOpt: Option[Int] = value.filter(_.isValidInt).map(_.toInt)
  def getVal: Int = {
    val n = getBigInt
    require(n.isValidInt, s"SvIntParam value $n is outside the Int range")
    n.toInt
  }
}

object SvIntParam {
  implicit def fromInt(value: Int): SvIntParam = fromBigInt(value)
  implicit def fromBigInt(value: BigInt): SvIntParam =
    new SvIntParam(Literal(value.toString), () => Some(value), Some(value))
  implicit def fromExpr(value: SvIntExpr): SvIntParam =
    new SvIntParam(value.form, () => value.value, value.constant)

  private[dsv] final class Registered(val input: SvIntExpr, val default: SvIntExpr)
      extends SvIntParam(null, () => input.value, None) with SvParameter {
    def dataType = "integer"
    def chiselParam = value.map(chisel3.IntParam(_))
  }
}

class SvBoolExpr private[dsv] (node: Node, evaluate: () => Option[Boolean]) extends SvExpr(node, oneBit) {
  private[dsv] def value: Option[Boolean] = evaluate()

  def &&(rhs: SvBoolExpr): SvBoolExpr =
    new SvBoolExpr(Binary("&&", this, rhs), () => value.flatMap(x => if (x) rhs.value else Some(false)))
  def ||(rhs: SvBoolExpr): SvBoolExpr =
    new SvBoolExpr(Binary("||", this, rhs), () => value.flatMap(x => if (x) Some(true) else rhs.value))
  override def unary_! : SvBoolExpr = new SvBoolExpr(Unary("!", this), () => value.map(!_))
}

private[dsv] object SvBoolExpr {
  def literal(b: Boolean): SvBoolExpr =
    new SvBoolExpr(Literal(if (b) "1'b1" else "1'b0", Some(if (b) BigInt(1) else BigInt(0))), () => Some(b))
}

/** A bit SV parameter, potentially symbolic when forwarded from another SV module. */
sealed class SvBoolParam private[dsv] (node: Node, evaluate: () => Option[Boolean]) extends SvBoolExpr(node, evaluate) {
  def getValOpt: Option[Boolean] = value
  def getVal: Boolean = value.getOrElse(throw new IllegalArgumentException("Symbolic SvBoolParam has no concrete value"))
}

object SvBoolParam {
  implicit def fromBoolean(value: Boolean): SvBoolParam = fromExpr(svBoolean(value))
  implicit def fromExpr(value: SvBoolExpr): SvBoolParam = new SvBoolParam(value.form, () => value.value)

  private[dsv] final class Registered(val input: SvBoolExpr, val default: SvBoolExpr)
      extends SvBoolParam(null, () => input.value) with SvParameter {
    def dataType = "bit"
    def chiselParam = value.map(x => chisel3.IntParam(if (x) BigInt(1) else BigInt(0)))
  }
}

final class SvLoopVar private[dsv] (fallback: String)
    extends SvIntExpr(null, () => None, None) {
  override private[chisel3] def forceAutoSeed(seed: String): this.type = this
  private[dsv] def name: String = DsvContext.identifier(seedOpt.getOrElse(fallback))
  override private[dsv] def form: Node = Atom(() => name)
}
