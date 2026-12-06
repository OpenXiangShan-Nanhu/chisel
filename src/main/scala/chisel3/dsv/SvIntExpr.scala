// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import SvExpr._

sealed trait SvIntArg {
  private[dsv] def expression: SvIntExpr
}
sealed trait SvBoolArg {
  private[dsv] def expression: SvBoolExpr
}

/** An integer expression that can be symbolic in SV and concrete at a Chisel boundary. */
class SvIntExpr private[dsv] (node: Node, evaluate: () => Option[BigInt], private[dsv] val constant: Option[BigInt])
    extends SvExpr(node, None) with SvIntArg {
  private[dsv] final def expression = this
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
  def literal(n: BigInt): SvIntExpr = new SvIntExpr(Atom(() => n.toString), () => Some(n), Some(n))
}

class SvBoolExpr private[dsv] (node: Node, evaluate: () => Option[Boolean]) extends SvExpr(node, oneBit)
    with SvBoolArg {
  private[dsv] final def expression = this
  private[dsv] def value: Option[Boolean] = evaluate()

  def &&(rhs: SvBoolExpr): SvBoolExpr =
    new SvBoolExpr(Binary("&&", this, rhs), () => value.flatMap(x => if (x) rhs.value else Some(false)))
  def ||(rhs: SvBoolExpr): SvBoolExpr =
    new SvBoolExpr(Binary("||", this, rhs), () => value.flatMap(x => if (x) Some(true) else rhs.value))
  override def unary_! : SvBoolExpr = new SvBoolExpr(Unary("!", this), () => value.map(!_))
}

private[dsv] object SvBoolExpr {
  def literal(b: Boolean): SvBoolExpr = new SvBoolExpr(Atom(() => if (b) "1'b1" else "1'b0"), () => Some(b))
}

final class SvLoopVar private[dsv] (fallback: String)
    extends SvIntExpr(null, () => None, None) {
  override private[chisel3] def forceAutoSeed(seed: String): this.type = this
  private[dsv] def name: String = DsvContext.identifier(seedOpt.getOrElse(fallback))
  override private[dsv] def form: Node = Atom(() => name)
}
