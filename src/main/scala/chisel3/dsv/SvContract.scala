// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import scala.language.implicitConversions
import chisel3.dsv.SvProperty.{Named, Sample}

trait SvContract { this: SvModule =>
  private[dsv] final val contractBlock = beginContract()

  /** SVA `@(posedge clock)`. */
  protected final def SvClocked[T](clock: SvClock)(body: => T): T = clocked(clock, None)(body)

  /** SVA `@(posedge clock) disable iff (reset)`. */
  protected final def SvClocked[T](clock: SvClock, reset: SvExpr)(body: => T): T =
    clocked(clock, Some(reset))(body)

  private def clocked[T](clock: SvClock, reset: Option[SvExpr])(body: => T): T = {
    requireConcurrent("SvClocked")
    require(sampling.isEmpty, "Nested SvClocked blocks are not supported")
    sampling = Some(clock -> reset)
    try body
    finally sampling = None
  }

  /** SVA `property name; @(posedge clock) ... p; endproperty`. */
  protected final def SvProperty(name: String, p: SvProperty): SvProperty = {
    requireConcurrent("SvProperty")
    val (clock, reset) = sampling.getOrElse(throw new IllegalArgumentException("SvProperty requires SvClocked"))
    block.reserve(name)
    val definition = SvStmt.PropertyDef(name, p, clock, reset)
    block.statements += definition
    Named(block, definition)
  }

  /** SVA `label: assert property (p)`, or `label: assert final (p)` without a clock. */
  protected final def SvEnsure(p: SvProperty, label: String = ""): Unit = property("assert", p, label)

  /** SVA `label: assume property (p)`, or `label: assume final (p)` without a clock.
    * Define `DSV_ENBALE_ASSUMPTION_<module>` for the emitted DUT name to enable its assumptions.
    */
  protected final def SvAssume(p: SvProperty, label: String = ""): Unit = property("assume", p, label)

  /** SVA `label: cover property (p)`, or `label: cover final (p)` without a clock. */
  protected final def SvCover(p: SvProperty, label: String = ""): Unit = property("cover", p, label)

  /** An SVA boolean expression matches a single sample. */
  protected implicit final def asSequence(x: SvExpr): SvSequence = Sample(x)

  protected implicit final class SampledExpr(private val x: SvExpr) {
    /** SVA `$past(x)`. Preserves the width of x. */
    def past: SvExpr = sampled("$past", x.widthExpr)

    /** SVA `$past(x, n)`. Preserves the width of x. */
    def past(n: Int): SvExpr = {
      require(n > 0, "past requires a positive history depth")
      sampled("$past", x.widthExpr, Some(n))
    }

    /** SVA `$stable(x)`. */
    def stable: SvExpr = sampled("$stable")

    /** SVA `$changed(x)`. */
    def changed: SvExpr = sampled("$changed")

    /** SVA `$rose(x)`. Tests the least significant bit. */
    def rose: SvExpr = sampled("$rose")

    /** SVA `$fell(x)`. Tests the least significant bit. */
    def fell: SvExpr = sampled("$fell")

    private def sampled(
      name: String,
      width: Option[SvIntExpr] = SvExpr.oneBit,
      depth: Option[Int] = None
    ): SvExpr = {
      require(sampling.nonEmpty, s"$name requires SvClocked")
      new SvExpr(SvExpr.Call(name, x, depth), width)
    }
  }

  private def property(kind: String, body: SvProperty, label: String): Unit = {
    requireConcurrent("Contract property")
    require(block.sees(contractBlock), "Property outside the contract")
    body match {
      case Named(scope, definition) =>
        require(block.sees(scope), s"Property ${definition.name} is out of scope")
        require(sampling.forall(_ == (definition.clock -> definition.reset)), "Property clock or reset mismatch")
      case _: Sample =>
      case _ => require(sampling.nonEmpty, "Temporal properties require SvClocked")
    }
    val name = Option(label).filter(_.nonEmpty)
    name.foreach(block.reserve)
    block.statements += SvStmt.Property(kind, body, sampling, name)
  }

  private[dsv] final def renderContract(targetName: String, contractName: String): SvRenderer.ContractSources =
    SvRenderer.contractSources(this, targetName, contractName)
}
