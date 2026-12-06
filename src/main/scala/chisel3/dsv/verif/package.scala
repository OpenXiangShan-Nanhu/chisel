// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

/** Reference models and system functions for use inside SvContract. */
package object verif {
  private[verif] def contract(what: String): SvModule = {
    val owner = DsvContext.module
    owner.requireContract(what)
    owner
  }

  private[verif] def packed(owner: SvModule, gen: => SvPacked): SvPacked = {
    val data = owner.inMode(DsvContext.TypeCapture)(gen)
    require(data.unbound, "Expected a fresh SvBits or SvBool type")
    data
  }

  private def system(name: String, x: SvExpr, width: Int): SvExpr = {
    contract(name)
    new SvExpr(SvExpr.Call(name, x), Some(svInt(width)))
  }

  /** SV `$countones(x)` counts known one bits and returns a 32-bit integer. */
  def SvCountOnes(x: SvExpr): SvExpr = {
    contract("$countones")
    SvExpr.integer(SvExpr.Call("$countones", x))
  }

  /** SV `$countbits(x, ...)`. Each control character is one of 0, 1, x or z. */
  def SvCountBits(x: SvExpr, first: Char, more: Char*): SvExpr = {
    contract("$countbits")
    def controls = (first +: more).map { c =>
      require("01xz".contains(c.toLower), s"Invalid countbits control: $c")
      SvExpr.literal(s"1'b${c.toLower}", SvExpr.oneBit)
    }
    SvExpr.integer(SvExpr.Invoke(() => "$countbits", x +: controls))
  }

  /** SV `$onehot(x)`. Use SvOnehotChk if X or Z must fail the check. */
  def SvOneHot(x: SvExpr): SvExpr = system("$onehot", x, 1)

  /** SV `$onehot0(x)`. Use SvOnehot0Chk if X or Z must fail the check. */
  def SvOneHot0(x: SvExpr): SvExpr = system("$onehot0", x, 1)

  private[verif] def checkUpdate(cond: SvExpr): Unit = {
    val owner = contract("Checked update")
    require(owner.mode == DsvContext.AlwaysMode("always_ff") || owner.mode == DsvContext.AlwaysMode("initial"),
      "Checked updates require SvAlwaysFF or SvInitial")
    owner.block.statements += SvStmt.ImmediateAssert(cond)
  }

  /** Checked updates to a contract-local SvValid register. In SvAlwaysFF both checks see the pre-edge state. */
  implicit final class CheckedValid[T <: SvData](private val slot: SvValid[T]) extends AnyVal {
    /** Assert that the slot is empty before accepting a new transaction. */
    def insert(value: SvExpr): Unit = {
      checkUpdate(slot.isEmpty)
      slot.put(value)
    }

    /** Assert that a transaction is present before consuming it. */
    def remove(): Unit = {
      checkUpdate(slot.valid)
      slot.clear()
    }
  }

  /** Interpolate DSV references when rendering the contract so its instance connects them. */
  implicit final class SvInterpolator(private val context: StringContext) extends AnyVal {
    def sv(args: SvExpr*): SvCode = new SvCode(context, args)
  }
}
