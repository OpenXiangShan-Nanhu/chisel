// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import SvExpr._

/** A SystemVerilog expression. Scala operator grouping is preserved when rendering it. */
class SvExpr private[dsv] (initial: Node, width: Option[SvIntExpr])
    extends SvNamed {
  private[dsv] def node: Node = initial
  private val origin = DsvContext.current.filter(_.sampling.isEmpty).map(m => (m.block, m.mode))
  private var namedIn: Option[SvBlock] = None
  private[dsv] def form: Node = namedIn.fold(node)(b => Atom(() => b.name(this, "wire")))
  private[dsv] def widthExpr: Option[SvIntExpr] = width
  private[dsv] def flatIndex: Option[FlatIndex] = None
  private[dsv] def autoWire: Boolean = true
  private[dsv] def integerResult: Boolean = false
  private[dsv] def signedResult: Boolean = integerResult
  private[dsv] def shape: Option[SvElement] = None
  private[dsv] def lvalues: Option[Seq[SvLeaf]] = None

  private[chisel3] override def forceAutoSeed(seed: String): this.type = {
    super.forceAutoSeed(seed)
    // Default-argument desugaring can pass compiler temporaries through the naming plugin.
    if (autoWire && !syntheticSeed(seed)) origin.foreach {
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
  private def arithmetic(op: String, rhs: SvExpr): SvExpr = {
    if (integerResult && (rhs.integerResult || rhs.isInstanceOf[SvIntExpr])) {
      requireActiveModule()
      integer(Binary(op, this, rhs))
    } else binary(op, rhs, widthExpr.orElse(rhs.widthExpr))
  }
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

  private def select(index: SvExpr, span: Option[(String, SvExpr)], width: Option[SvIntExpr]): SvExpr = {
    requireActiveModule()
    // SV does not allow a second select on an indexed part-select. Rebase it on the original vector.
    def selection(baseForm: Node): Select = baseForm match {
      case Select(base, offset, Some((" +: ", _))) =>
        span match {
          case Some((":", low)) => Select(base, addIndex(offset, low), Some(" +: " -> width.get))
          case _ => Select(base, addIndex(offset, index), span)
        }
      case _ => Select(this, index, span)
    }
    // Build offsets during elaboration. A later asSvBits can still change the
    // backing declaration before rendering, including for an earlier sub-slice.
    val flat = flatIndex.filterNot(_.array.flattened)
    val linear: Option[Node] = flat.flatMap(p => shape.map(elem => selection(p.select(elem))))
    new SvExpr(selection(form), width) {
      override private[dsv] def node = if (flat.exists(_.array.flattened)) linear.getOrElse(super.node) else super.node
      override private[dsv] def lvalues = SvExpr.this.lvalues
    }
  }

  def apply(index: SvExpr): SvExpr = shape match {
    case Some(array: SvArray) =>
      requireActiveModule()
      val element = array.sample
      val flat = flatIndex.map(_.advance(array.length, index))
      val native = Select(this, index, None)
      val linear = flat.map(_.select(element))
      new SvExpr(native, if (flat.exists(_.array.port.nonEmpty)) Some(element.totalWidth) else element.widthExpr) {
        override private[dsv] def node = if (flat.exists(_.array.flattened)) linear.get else native
        override private[dsv] def shape = Some(element)
        override private[dsv] def flatIndex = flat
        override private[dsv] def lvalues = SvExpr.this.lvalues
      }
    case _ => select(index, None, oneBit)
  }
  def apply(high: SvIntExpr, low: SvIntExpr): SvExpr =
    select(high, Some(":" -> low), Some(high - low + 1))
  def range(base: SvExpr, width: SvIntExpr): SvExpr = select(base, Some(" +: " -> width), Some(width))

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
  def syntheticSeed(seed: String): Boolean = seed.matches("x\\$[0-9]+")

  def requireActiveModule(): Unit =
    require(DsvContext.current.nonEmpty, "DSV operation requires an active SvModule; use .chisel in Chisel")

  sealed trait Node
  final case class Atom(text: () => String) extends Node
  final case class Literal(text: String, value: Option[BigInt] = None) extends Node
  final case class Unary(op: String, arg: SvExpr) extends Node
  final case class Binary(op: String, lhs: SvExpr, rhs: SvExpr) extends Node
  final case class Mux(cond: SvExpr, yes: SvExpr, no: SvExpr) extends Node
  final case class Select(base: SvExpr, index: SvExpr, span: Option[(String, SvExpr)]) extends Node
  final case class Call(name: String, arg: SvExpr, depth: Option[Int] = None) extends Node
  final case class Invoke(target: () => String, args: Seq[SvExpr]) extends Node
  final case class Cat(args: Seq[SvExpr], multiline: Boolean = false) extends Node
  final case class Repeat(count: SvIntExpr, arg: SvExpr) extends Node
  final case class Cast(width: SvIntExpr, arg: SvExpr) extends Node

  // Only expressions made entirely of literals can cross a module boundary verbatim.
  // Named wires, parameters and other references all render as deferred atoms.
  def isConstant(expr: SvExpr): Boolean = expr.form match {
    case _: Literal => true
    case _: Atom | _: Invoke => false
    case Unary(_, x) => isConstant(x)
    case Binary(_, x, y) => isConstant(x) && isConstant(y)
    case Mux(c, x, y) => isConstant(c) && isConstant(x) && isConstant(y)
    case Select(base, index, span) => isConstant(base) && isConstant(index) && span.forall(s => isConstant(s._2))
    case Call(_, arg, _) => isConstant(arg)
    case Cat(args, _) => args.forall(isConstant)
    case Repeat(count, arg) => isConstant(count) && isConstant(arg)
    case Cast(width, arg) => isConstant(width) && isConstant(arg)
  }

  // Preserve SvIntExpr for constant/genvar lvalues, even when the public index type is SvExpr.
  private def addIndex(x: SvExpr, y: SvExpr): SvExpr = (x, y) match {
    case (a: SvIntExpr, b: SvIntExpr) => a + b
    case (a: SvIntExpr, _) if a.constant.contains(BigInt(0)) => y
    case (_, b: SvIntExpr) if b.constant.contains(BigInt(0)) => x
    case _ => x + y
  }

  private def scaleIndex(index: SvExpr, stride: SvIntExpr): SvExpr = index match {
    case i: SvIntExpr if i.constant.contains(BigInt(0)) => i
    case i: SvIntExpr => i * stride
    case _ if stride.constant.contains(BigInt(1)) => index
    case _ => index * stride
  }

  /** Row-major index accumulated so far, before scaling by the remaining element width. */
  final case class FlatIndex(array: SvArray, linear: SvExpr) {
    def advance(length: SvIntExpr, index: SvExpr): FlatIndex =
      FlatIndex(array, addIndex(scaleIndex(linear, length), index))

    private def slice(width: SvIntExpr): Select =
      Select(array, scaleIndex(linear, width), Some(" +: " -> width))

    def select(element: SvElement): Select = element match {
      case _: SvBool => Select(array, linear, None)
      case _ => slice(element.totalWidth)
    }
  }

  def integer(value: Node): SvExpr = new SvExpr(value, Some(svInt(32))) {
    override private[dsv] def integerResult = true
  }

  def oneBit: Option[SvIntExpr] = Some(SvIntExpr.literal(1))
  def literal(text: String, width: Option[SvIntExpr], value: Option[BigInt] = None): SvExpr =
    new SvExpr(Literal(text, value), width)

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
    val value = if (unknown) None else Some(BigInt(digits, alphabet.length))
    val width = if (bits != 0) bits * digits.length else value.fold(1)(_.bitLength.max(1))
    literal(s"$width'$normalized", Some(SvIntExpr.literal(width)), value)
  }

  def sized(value: BigInt, width: SvIntExpr): SvExpr = {
    require(value >= 0, "SV literal must be unsigned")
    width.constant match {
      case Some(w) =>
        require(w > 0, "SV literal width must be positive")
        val digits = if (value == 0 || (w == 1 && value == 1)) s"b$value" else s"d$value"
        val bits = if (value.bitLength <= w) value else value & ((BigInt(1) << w.toInt) - 1)
        literal(s"$w'$digits", Some(width), Some(bits))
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

  def concat(args: Seq[SvExpr], multiline: Boolean = false): SvExpr = {
    require(args.nonEmpty, "SvCat requires at least one operand")
    def width = args.map(_.widthExpr).reduce((a, b) => for (x <- a; y <- b) yield x + y)
    new SvExpr(Cat(args, multiline), width) {
      override private[dsv] def lvalues =
        if (args.forall(_.lvalues.nonEmpty)) Some(args.flatMap(_.lvalues.get)) else None
    }
  }
}

