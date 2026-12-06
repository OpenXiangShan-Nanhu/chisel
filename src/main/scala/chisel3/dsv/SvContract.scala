// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import scala.language.implicitConversions
import chisel3.dsv.SvProperty.{BinaryProperty, Named, Sample}

trait SvContract { this: SvModule =>
  require(!(this.isInstanceOf[SvUnprovenContract] && this.isInstanceOf[SvE2EContract]),
    "SvUnprovenContract cannot be combined with SvE2EContract")
  private[dsv] final val contractBlock = beginContract()

  /** Include these statements only in FPV exports, sharing names with the enclosing block. */
  protected final def SvFpvOnly(body: => Unit): Unit = {
    requireContract("SvFpvOnly")
    val statements = block.statements
    val start = statements.size
    body
    val inner = statements.iterator.drop(start).toVector
    statements.takeInPlace(start)
    statements += SvStmt.FpvOnly(inner)
  }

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

  /** SVA `cond |-> p` (overlapped implication). */
  protected final def SvWhen(cond: SvSequence)(p: SvProperty): SvProperty = BinaryProperty(cond, "|->", p)

  /** SVA `cond |=> p` (non-overlapped implication). */
  protected final def SvWhenNext(cond: SvSequence)(p: SvProperty): SvProperty = BinaryProperty(cond, "|=>", p)

  /** SVA `label: assert property (p)`, or `label: assert final (p)` without a clock. */
  protected final def SvEnsure(p: SvProperty, label: String = ""): Unit = property("assert", p, label)
  protected final def SvEnsure(label: String, p: SvProperty): Unit = property("assert", p, label)

  /** SVA `label: assume property (p)`, or `label: assume final (p)` without a clock.
    * Standard exports assert assumptions. In FPV, define `DSV_ENABLE_ASSUMPTION_<module>` to enable them.
    */
  protected final def SvAssume(p: SvProperty, label: String = ""): Unit = property("assume", p, label)
  protected final def SvAssume(label: String, p: SvProperty): Unit = property("assume", p, label)

  /** SVA `label: cover property (p)`, or `label: cover final (p)` without a clock. */
  protected final def SvCover(p: SvProperty, label: String = ""): Unit = property("cover", p, label)
  protected final def SvCover(label: String, p: SvProperty): Unit = property("cover", p, label)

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
    require(kind != "assume" || !this.isInstanceOf[SvUnprovenContract],
      "SvAssume is not allowed in SvUnprovenContract")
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

  private[dsv] final def renderContract(
    targetName: String, contractName: String, fpv: Boolean
  ): Option[SvRenderer.ContractSources] =
    SvRenderer.contractSources(this, targetName, contractName, fpv)
}

/** A port and parameter contract whose assumptions and guarantees swap when the DUT is blackboxed. */
trait SvE2EContract extends SvContract { this: SvModule => }

/** A contract whose guarantees and covers are checked in both standard and FPV exports. */
trait SvUnprovenContract extends SvContract { this: SvModule => }

/** Mark an exported DUT as an FPV root and optionally provide parameter overrides.
  * Mix this into a separate subclass of the DUT in the FPV sub-module.
  */
trait SvFpvTarget { this: SvModule =>
  def fpvParamConfigs: Seq[Map[String, Any]] = Nil

  /** Cartesian product in axis order. An empty matrix selects the DUT defaults. */
  protected final def matrix(axes: (String, Seq[Any])*): Seq[Map[String, Any]] = {
    require(axes.map(_._1).distinct.size == axes.size, "Duplicate FPV matrix parameter")
    axes.foldLeft(Seq(Map.empty[String, Any])) { case (configs, (name, values)) =>
      require(values.nonEmpty, s"Empty FPV matrix axis: $name")
      for (config <- configs; value <- values) yield config.updated(name, value)
    }
  }
}
