// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import SvProperty._

/** An SVA property. Only sequences can start an implication or a concatenation. */
sealed trait SvProperty {
  /** SVA `p until q`. Weak, exclusive of the cycle where q holds. */
  final def until(q: SvProperty): SvProperty = BinaryProperty(this, "until", q)

  /** SVA `p s_until q`. Requires q to occur. */
  final def sUntil(q: SvProperty): SvProperty = BinaryProperty(this, "s_until", q)

  /** SVA `s_eventually p`. */
  final def eventually: SvProperty = UnaryProperty("s_eventually", this)

  /** SVA `s_eventually [lo:hi] p`. Offsets start at zero. */
  final def eventually(cycles: Range): SvProperty = UnaryProperty(s"s_eventually [${bounds(cycles)}]", this)

  /** SVA `always p`. */
  final def always: SvProperty = UnaryProperty("always", this)

  /** SVA `always [lo:hi] p`. */
  final def always(cycles: Range): SvProperty = UnaryProperty(s"always [${bounds(cycles)}]", this)

  /** SVA `always (not p)`. */
  final def never: SvProperty = UnaryProperty("not", this).always
}

/** A sequence can also be used as a property. */
sealed trait SvSequence extends SvProperty {
  /** SVA `1'b1 ##1 s`. */
  final def next: SvSequence = next(1)

  /** SVA `1'b1 ##n s`. */
  final def next(n: Int): SvSequence = {
    require(n > 0, "next requires a positive delay")
    Concat(True, n.toString, this)
  }

  /** SVA `s [*n]` (consecutive repetition). */
  final def repeat(n: Int): SvSequence = {
    require(n > 0, "repeat requires a positive count")
    Repetition(this, n.toString)
  }

  /** SVA `s [*lo:hi]` (consecutive repetition). */
  final def repeat(counts: Range): SvSequence = Repetition(this, bounds(counts, 1))

  /** SVA `s ##0 t`. */
  final def `then`(t: SvSequence): SvSequence = after(0, t)

  /** SVA `s ##1 t`. */
  final def followed(t: SvSequence): SvSequence = after(1, t)

  /** SVA `s ##n t`. Count from the last sample of s. */
  final def after(n: Int, t: SvSequence): SvSequence = {
    require(n >= 0, "after requires a non-negative delay")
    Concat(this, n.toString, t)
  }

  /** SVA `s ##[lo:hi] t`. */
  final def after(cycles: Range, t: SvSequence): SvSequence = Concat(this, s"[${bounds(cycles)}]", t)

  /** SVA `s within (1'b1 [*n])`. The match spans n samples including the current one. */
  final def within(n: Int): SvSequence = within(True.repeat(n))

  /** SVA `s within t`. */
  final def within(t: SvSequence): SvSequence = Within(this, t)

  /** SVA `x throughout s`. The expression x must hold on every sample of s. */
  final def throughout(other: SvSequence): SvSequence = (this, other) match {
    case (Sample(x), s) => Throughout(x, s)
    case (s, Sample(x)) => Throughout(x, s)
    case _ => throw new IllegalArgumentException("throughout requires a sampled expression and a sequence")
  }

  /** SVA `s |-> p` (overlapped implication). */
  final def implies(p: SvProperty): SvProperty = BinaryProperty(this, "|->", p)

  /** SVA `s |=> p` (non-overlapped implication). */
  final def nextImplies(p: SvProperty): SvProperty = BinaryProperty(this, "|=>", p)

  /** SVA `s |-> p`. */
  final def when(p: SvProperty): SvProperty = implies(p)

  /** SVA `s |=> p`. */
  final def nextWhen(p: SvProperty): SvProperty = nextImplies(p)
}

private[dsv] object SvProperty {
  def bounds(range: Range, min: Int = 0): String = {
    require(range.nonEmpty && range.step == 1 && range.start >= min,
      s"Expected a non-empty, ascending unit-step range starting at or above $min")
    s"${range.start}:${range.last}"
  }

  final case class Named(scope: SvBlock, definition: SvStmt.PropertyDef) extends SvProperty
  case object True extends SvSequence
  final case class Sample(value: SvExpr) extends SvSequence
  final case class Concat(left: SvSequence, delay: String, right: SvSequence) extends SvSequence
  final case class Repetition(seq: SvSequence, count: String) extends SvSequence
  final case class Within(seq: SvSequence, window: SvSequence) extends SvSequence
  final case class Throughout(cond: SvExpr, seq: SvSequence) extends SvSequence
  final case class UnaryProperty(op: String, value: SvProperty) extends SvProperty
  final case class BinaryProperty(left: SvProperty, op: String, right: SvProperty) extends SvProperty

  /**
    * Verilator's concurrent assertion support is intentionally tracked here instead of in the
    * renderer.  This keeps the decision attached to the SVA tree and makes named property
    * declarations and their uses agree.  The predicate is conservative for constructs that
    * Verilator parses only partially or rejects outright.
    */
  def supportedByVerilator(p: SvProperty): Boolean = {
    def singleCycle(value: SvProperty): Boolean = value match {
      case True | Sample(_) => true
      case Named(_, definition) => supportedByVerilator(definition.body) && singleCycle(definition.body)
      case UnaryProperty("not", value) => singleCycle(value)
      case _ => false
    }

    def hasRangedDelay(value: SvProperty): Boolean = value match {
      case Concat(left, delay, right) => delay.startsWith("[") || hasRangedDelay(left) || hasRangedDelay(right)
      case Repetition(seq, _) => hasRangedDelay(seq)
      case Within(seq, window) => hasRangedDelay(seq) || hasRangedDelay(window)
      case Throughout(_, seq) => hasRangedDelay(seq)
      case UnaryProperty(_, value) => hasRangedDelay(value)
      case BinaryProperty(left, _, right) => hasRangedDelay(left) || hasRangedDelay(right)
      case Named(_, definition) => hasRangedDelay(definition.body)
      case _ => false
    }

    p match {
      case True | Sample(_) => true
      case Named(_, definition) => supportedByVerilator(definition.body)
      case Concat(left, _, right) => supportedByVerilator(left) && supportedByVerilator(right)
      // Verilator supports repetition of a one-cycle expression.  A multi-cycle operand such
      // as (a ##1 b)[*2] remains unsupported.
      case Repetition(seq, _) => supportedByVerilator(seq) && singleCycle(seq)
      case Within(seq, window) =>
        supportedByVerilator(seq) && supportedByVerilator(window) &&
          !hasRangedDelay(seq) && !hasRangedDelay(window)
      case Throughout(_, seq) => supportedByVerilator(seq)
      case UnaryProperty(op, value) if op.startsWith("s_eventually [") => false
      case UnaryProperty("s_eventually", value) => supportedByVerilator(value) && singleCycle(value)
      case UnaryProperty(op, value) if op.startsWith("always [") =>
        supportedByVerilator(value) && singleCycle(value)
      case UnaryProperty(_, value) => supportedByVerilator(value)
      case BinaryProperty(left, op, right) if op == "until" || op == "s_until" =>
        supportedByVerilator(left) && supportedByVerilator(right) && singleCycle(left) && singleCycle(right)
      case BinaryProperty(left, _, right) => supportedByVerilator(left) && supportedByVerilator(right)
    }
  }
}
