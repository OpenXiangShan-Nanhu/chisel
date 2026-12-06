// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import SvExpr._

/** A SystemVerilog expression. Scala operator grouping is preserved when rendering it. */
class SvExpr private[dsv] (private[dsv] val node: Node, private[dsv] val widthExpr: Option[SvIntExpr])
    extends SvNamed {
  private val origin = DsvContext.current.map(m => (m.block, m.mode))
  private var namedIn: Option[SvBlock] = None
  private[dsv] def form: Node = namedIn.fold(node)(b => Atom(() => b.name(this, "wire")))
  private[dsv] def autoWire: Boolean = true
  private[dsv] def shape: Option[SvElement] = None
  private[dsv] def lvalues: Option[Seq[SvLeaf]] = None

  private[chisel3] override def forceAutoSeed(seed: String): this.type = {
    super.forceAutoSeed(seed)
    // Default-argument desugaring can pass compiler temporaries through the naming plugin.
    if (autoWire && !seed.matches("x\\$[0-9]+")) origin.foreach {
      case (block, DsvContext.StatementMode) if widthExpr.nonEmpty && namedIn.isEmpty =>
        namedIn = Some(block)
        block.statements += SvStmt.NamedWire(this)
      case (_, _: DsvContext.AlwaysMode) =>
        throw new IllegalArgumentException(s"Cannot name expression '$seed' inside a procedural block")
      case _ =>
    }
    this
  }

  private def unary(op: String, width: Option[SvIntExpr]): SvExpr = {
    requireActiveModule()
    new SvExpr(Unary(op, this), width)
  }
  private def binary(op: String, rhs: SvExpr, width: Option[SvIntExpr]): SvExpr = {
    requireActiveModule()
    new SvExpr(Binary(op, this, rhs), width)
  }
  private def arithmetic(op: String, rhs: SvExpr): SvExpr = binary(op, rhs, widthExpr.orElse(rhs.widthExpr))
  private def comparison(op: String, rhs: SvExpr): SvExpr = binary(op, rhs, oneBit)

  def +(rhs: SvExpr): SvExpr = arithmetic("+", rhs)
  def -(rhs: SvExpr): SvExpr = arithmetic("-", rhs)
  def *(rhs: SvExpr): SvExpr = arithmetic("*", rhs)
  def /(rhs: SvExpr): SvExpr = arithmetic("/", rhs)
  def %(rhs: SvExpr): SvExpr = arithmetic("%", rhs)
  def &(rhs: SvExpr): SvExpr = arithmetic("&", rhs)
  def |(rhs: SvExpr): SvExpr = arithmetic("|", rhs)
  def ^(rhs: SvExpr): SvExpr = arithmetic("^", rhs)
  def <<(rhs: SvExpr): SvExpr = binary("<<", rhs, widthExpr)
  def >>(rhs: SvExpr): SvExpr = binary(">>", rhs, widthExpr)
  def ===(rhs: SvExpr): SvExpr = comparison("==", rhs)
  def =/=(rhs: SvExpr): SvExpr = comparison("!=", rhs)
  def <(rhs: SvExpr): SvExpr = comparison("<", rhs)
  def <=(rhs: SvExpr): SvExpr = comparison("<=", rhs)
  def >(rhs: SvExpr): SvExpr = comparison(">", rhs)
  def >=(rhs: SvExpr): SvExpr = comparison(">=", rhs)
  def &&(rhs: SvExpr): SvExpr = comparison("&&", rhs)
  def ||(rhs: SvExpr): SvExpr = comparison("||", rhs)
  def unary_! : SvExpr = unary("!", oneBit)
  def unary_~ : SvExpr = unary("~", widthExpr)
  def unary_- : SvExpr = unary("-", widthExpr)
  def orR: SvExpr = unary("|", oneBit)
  def andR: SvExpr = unary("&", oneBit)
  def xorR: SvExpr = unary("^", oneBit)

  private def select(index: SvExpr, span: Option[(String, SvExpr)], selected: Option[SvElement], width: Option[SvIntExpr]): SvExpr = {
    requireActiveModule()
    new SvExpr(Select(this, index, span), width) {
      override private[dsv] def shape = selected
      override private[dsv] def lvalues = SvExpr.this.lvalues
    }
  }

  def apply(index: SvExpr): SvExpr = {
    val element = shape.flatMap(_.element)
    select(index, None, element, element.fold(oneBit)(_.widthExpr))
  }
  def apply(high: SvIntExpr, low: SvIntExpr): SvExpr =
    select(high, Some(":" -> low), None, Some(high - low + 1))
  def range(base: SvExpr, width: SvIntExpr): SvExpr = select(base, Some(" +: " -> width), None, Some(width))

  def :=(rhs: SvExpr)(implicit sourceInfo: chisel3.experimental.SourceInfo): Unit = DsvContext.current match {
    case Some(m) => m.assign(this, rhs)
    case None =>
      (this, rhs) match {
        case (lhsData: SvData, rhsData: SvData) => lhsData.chisel := rhsData.chisel
        case _ => throw new IllegalArgumentException("DSV assignment outside SvModule requires bound SvIO ports")
      }
  }
}

private[dsv] object SvExpr {
  def requireActiveModule(): Unit =
    require(DsvContext.current.nonEmpty, "DSV operation requires an active SvModule; use .chisel in Chisel")

  sealed trait Node
  final case class Atom(text: () => String) extends Node
  final case class Unary(op: String, arg: SvExpr) extends Node
  final case class Binary(op: String, lhs: SvExpr, rhs: SvExpr) extends Node
  final case class Mux(cond: SvExpr, yes: SvExpr, no: SvExpr) extends Node
  final case class Select(base: SvExpr, index: SvExpr, span: Option[(String, SvExpr)]) extends Node
  final case class Call(name: String, arg: SvExpr) extends Node
  final case class Cat(args: Seq[SvExpr]) extends Node
  final case class Repeat(count: SvIntExpr, arg: SvExpr) extends Node
  final case class Cast(width: SvIntExpr, arg: SvExpr) extends Node

  def oneBit: Option[SvIntExpr] = Some(SvIntExpr.literal(1))
  def literal(text: String, width: Option[SvIntExpr]): SvExpr = new SvExpr(Atom(() => text), width)

  def based(text: String): SvExpr = {
    val normalized = text.toLowerCase(java.util.Locale.ROOT).replace("_", "")
    require(normalized.length >= 2, s"Invalid SV literal: $text")
    val digits = normalized.tail
    val (alphabet, bits) = normalized.head match {
      case 'b' => ("01", 1)
      case 'o' => ("01234567", 3)
      case 'h' => ("0123456789abcdef", 4)
      case 'd' => ("0123456789", 0)
      case _   => throw new IllegalArgumentException(s"Invalid SV literal: $text")
    }
    val unknown = digits.exists("xz?".contains(_))
    require(digits.forall(c => (alphabet + "xz?").contains(c)) &&
      (bits != 0 || !unknown || digits.length == 1), s"Invalid SV literal: $text")
    val width = if (bits != 0) bits * digits.length else if (unknown) 1 else BigInt(digits).bitLength.max(1)
    literal(s"$width'$normalized", Some(SvIntExpr.literal(width)))
  }

  def sized(value: BigInt, width: SvIntExpr): SvExpr = {
    require(value >= 0, "SV literal must be unsigned")
    width.constant match {
      case Some(w) =>
        require(w > 0, "SV literal width must be positive")
        val digits = if (value == 0 || (w == 1 && value == 1)) s"b$value" else s"d$value"
        literal(s"$w'$digits", Some(width))
      case None if value == 0 => new SvExpr(Repeat(width, literal("1'b0", oneBit)), Some(width))
      case None               => new SvExpr(Cast(width, SvIntExpr.literal(value)), Some(width))
    }
  }

  def dontCare(width: SvIntExpr): SvExpr = width.constant match {
    case Some(w) =>
      require(w > 0, "SV literal width must be positive")
      literal(s"$w'bx", Some(width))
    case None =>
      new SvExpr(Repeat(width, literal("1'bx", oneBit)), Some(width))
  }

  def concat(args: Seq[SvExpr]): SvExpr = {
    require(args.nonEmpty, "SvCat requires at least one operand")
    def width = args.map(_.widthExpr).reduce((a, b) => for (x <- a; y <- b) yield x + y)
    new SvExpr(Cat(args), width) {
      override private[dsv] def lvalues =
        if (args.forall(_.lvalues.nonEmpty)) Some(args.flatMap(_.lvalues.get)) else None
    }
  }
}

