// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import org.scalatest.funsuite.AnyFunSuite

class DsvContractSpec extends AnyFunSuite {
  class SampleImpl extends SvModule with SvExport {
    protected val WIDTH = SvParam(8, 8)
    private val UNUSED = SvParam(5, 5)
    protected val SIZE = SvLocalParam(WIDTH + 1)
    val clock = SvIO(Input(SvClock()))
    val reset = SvIO(Input(SvAsyncReset()))
    val din = SvIO(Input(SvBits(SIZE)))
    val unused = SvIO(Input(SvBits(UNUSED)))
    protected val data = SvReg(SvBits(SIZE))
    protected val active = din.orR
    SvAlwaysFF(clock) { data := din }
  }

  class SampleContract extends SampleImpl with SvContract {
    SvClocked(clock, reset) {
      val held = data === data.past
      SvAssume(active.rose.when(din.orR))
      SvEnsure((!active).nextWhen(held || !data.orR))
      SvCover(active.fell)
    }
  }

  test("direct contract emission preserves sampled expressions and captures transitive width dependencies") {
    val source = SvExporter.emit(new SampleContract)
    assert(source.map(_.moduleName) == Seq("SampleContract"))
    val text = source.head.text.filterNot(_.isWhitespace)
    Seq("parameterintegerWIDTH=8", "localparamintegerSIZE=WIDTH+1", "inputwire[SIZE-1:0]data",
      "inputwireactive", "assumeproperty", "assertproperty", "coverproperty", "$past(data)",
      "$rose(active)", "$fell(active)", "|->", "|=>").foreach(s => assert(text.contains(s), text))
    assert(!text.contains("UNUSED") && !text.contains("unused") && !text.contains("always_ff"))
    assert(!text.contains("held"))
    assert(SvExporter.emit(new SampleImpl).map(_.moduleName) == Seq("Sample"))
  }

  class TemporalContract extends SampleImpl with SvContract {
    SvClocked(clock) {
      val a = active
      val b = din.orR
      val history: SvExpr = data.past(3)
      val burst: SvSequence = (a && b).past(3).repeat(4).followed(b)
      val response: SvProperty = burst.nextImplies(history === din)
      SvEnsure(response)
      SvAssume(a.stable.implies(b.changed))
      SvCover(a.repeat(2 to 5).after(3, b).after(0, a))
      SvCover(a.next.followed(b.next(3)))
      SvCover(a.then(b))
      SvCover(a.after(1 to 3, b).within(5))
      SvCover(a.within(b.repeat(4)))
      SvEnsure(a.throughout(b.repeat(2)))
      SvEnsure(b.repeat(2).throughout(a))
      SvEnsure(a.until(b))
      SvEnsure(a.sUntil(b))
      SvEnsure(a.when(b.eventually))
      SvEnsure(a.when(b.eventually(1 to 5)))
      SvEnsure(a.nextWhen(b.always))
      SvEnsure(a.when(b.always(0 to 2)))
      SvEnsure(a.when(b.never))
    }
  }

  test("fluent sequences and properties preserve SVA grouping, ranges and sampled values") {
    val text = SvExporter.emit(new TemporalContract).head.text.filterNot(_.isWhitespace)
    Seq("($past(active&&|din,3))[*4]", "##1(|din)", "|=>($past(data,3)==din)",
      "($stable(active))|->($changed(|din))", "(active)[*2:5]", "##3(|din)", "##0(active)", "(active)##0(|din)",
      "1'b1##1(active)", "1'b1##3(|din)", "##[1:3]", "within(1'b1[*5])", "within((|din)[*4])",
      "(active)throughout((|din)[*2])", "(active)until(|din)", "(active)s_until(|din)",
      "s_eventually(|din)", "s_eventually[1:5](|din)", "always(|din)", "always[0:2](|din)",
      "always(not(|din))").foreach(s => assert(text.contains(s), s + " missing in " + text))
    assert(!text.contains("disableiff") && !text.contains("reset") && !text.contains("unused"))
  }

  test("SVA unsupported by Verilator is guarded while supported properties stay visible") {
    class VerilatorCompatibilityContract extends SampleImpl with SvContract {
      SvClocked(clock) {
        SvEnsure(active.until(din.orR), "boolean_until")
        SvEnsure(active.eventually(1 to 3), "bounded_eventually")
        SvCover(active.after(1 to 3, active).within(4), "ranged_within")
        SvCover(active.repeat(2), "simple_repeat")
      }
    }

    val text = SvExporter.emit(new VerilatorCompatibilityContract).head.text
    val guarded = "(?s)`ifndef VERILATOR(.*?)`endif".r.findAllMatchIn(text).map(_.group(1)).mkString
    assert(guarded.contains("bounded_eventually"), text)
    assert(guarded.contains("ranged_within"), text)
    assert(text.contains("boolean_until") && text.contains("simple_repeat"), text)
    assert(!guarded.contains("boolean_until") && !guarded.contains("simple_repeat"), text)
  }

  class LayoutContract extends SampleImpl with SvContract {
    val held = SvClocked(clock, reset) {
      SvProperty("p_hold", (!active).nextWhen(data.stable))
    }
    SvEnsure(held, "check_hold")
    SvAssume(held, "assume_hold")
    SvCover(held)
    SvClocked(clock, reset) {
      SvEnsure(active, "check_active")
      SvAssume(active.when(din.orR), "valid_data")
      SvCover(active)
    }
    SvEnsure(active, "check_comb")
    SvAssume(active, "assume_comb")
    SvCover(active)
    SvEnsure(!active || data.orR)
  }

  test("concurrent and immediate contract directives use multiline expressions") {
    val text = SvExporter.emit(new LayoutContract).head.text
    assert(text.contains("  property p_hold;\n    @(posedge clock) disable iff (reset)\n    (!active) |=>"), text)
    assert(text.filterNot(_.isWhitespace).contains("(!active)|=>($stable(data));endproperty"), text)
    Seq("check_hold: assert", "assume_hold: assume", "cover").foreach { directive =>
      assert(text.contains(s"  $directive property (\n    p_hold\n  );"), text)
    }
    Seq("check_active: assert", "valid_data: assume", "cover").foreach { directive =>
      assert(text.contains(s"  $directive property (\n    @(posedge clock) disable iff (reset)\n    ("), text)
    }
    assert(text.contains("    (active)\n  );"), text)
    Seq("check_comb: assert", "assume_comb: assume", "cover").foreach { directive =>
      assert(text.contains(s"  always_comb $directive final (\n    active\n  );"), text)
    }
    assert(text.contains("  always_comb assert final (\n    !active || |data\n  );"), text)
    assert(!text.contains("verilog_format") && !text.contains("__DSV_"))
  }

  test("only assumptions are opt-in, grouped by the emitted DUT name including its prefix") {
    val text = chisel3.withModulePrefix("chip") { SvExporter.emit(new LayoutContract).head.text }
    val guard = "`ifdef DSV_ENBALE_ASSUMPTION_chip_Sample"
    val blocks = ("(?s)" + guard + "\n(.*?)`endif").r
    val guarded = blocks.findAllMatchIn(text).map(_.group(1)).toList
    assert(guarded.size == 3, text)
    assert(guarded.head.contains("assume_hold: assume property"), text)
    assert(guarded(1).contains("valid_data: assume property"), text)
    assert(guarded.last.contains("always_comb assume_comb: assume final"), text)
    val disabled = blocks.replaceAllIn(text, "")
    assert(!disabled.contains("assume"), disabled)
    assert(disabled.contains("check_hold: assert") && disabled.contains("cover property"), disabled)
    assert(disabled.contains("property p_hold;") && disabled.contains("check_comb: assert final"), disabled)
  }

  test("nested assumptions share one switch per run and keep Verilator exclusions inside it") {
    class NestedContract extends SampleImpl with SvContract {
      SvFor(0, 2, name = "gen_lane") { i =>
        SvClocked(clock) {
          SvAssume(din(i), "input_bit")
          SvAssume(active.eventually(1 to 3), "bounded")
          SvEnsure(active, "output_bit")
        }
      }
    }
    val text = SvExporter.emit(new NestedContract).head.text
    val guard = "`ifdef DSV_ENBALE_ASSUMPTION_Sample"
    assert(text.indexOf(guard) >= 0 && text.indexOf(guard) == text.lastIndexOf(guard), text)
    val compact = text.filterNot(_.isWhitespace)
    assert(compact.contains(guard.replace(" ", "") + "input_bit:assumeproperty"), text)
    assert(compact.contains("`ifndefVERILATORbounded:assumeproperty"), text)
    assert(compact.contains("`endif`endifoutput_bit:assertproperty"), text)
  }

  class GeneratedImpl extends SvModule with SvExport {
    val clock = SvIO(Input(SvClock()))
    val din = SvIO(Input(SvBits(2)))
    val out = SvIO(Output(SvBool()))
    SvFor(0, 2, name = "gen_lane") { i =>
      val hit = SvBool()
      hit := din(i)
    }
    out := "gen_lane[0].hit".expr
  }

  class GeneratedContract extends GeneratedImpl with SvContract {
    SvClocked(clock) {
      val hit = "gen_lane[0].hit".expr
      val p = SvProperty("p_hit", hit === din(0))
      SvEnsure(p, "check_hit")
      SvCover(hit)
    }
  }

  test("inline hierarchical expressions preserve generate indices and do not create ports") {
    val dut = SvExporter.emit(new GeneratedImpl).head.text
    assert(dut.contains("assign out = gen_lane[0].hit;"), dut)
    val text = SvExporter.emit(new GeneratedContract).head.text
    assert(text.contains("gen_lane[0].hit == din[0]"), text)
    assert(text.contains("  check_hit: assert property (\n    p_hit\n  );"), text)
    assert(!text.contains("input wire hit") && !text.contains("input wire gen_lane"))
    assert(SvRenderer.expr("gen_aaa[0]".expr) == "gen_aaa[0]")
    assert(SvRenderer.expr("a || b".expr) == "(a || b)")
    intercept[IllegalArgumentException]("a; assign b = c".expr)
  }

  test("explicit property names and directive labels must be valid and unique in their scope") {
    class InvalidNames extends SampleImpl with SvContract {
      SvClocked(clock) {
        val p = SvProperty("p_valid", active)
        intercept[IllegalArgumentException](SvProperty("p_valid", active))
        intercept[IllegalArgumentException](SvEnsure(p, "invalid name"))
        intercept[IllegalArgumentException](SvEnsure(p, "p_valid"))
        SvEnsure(p, "check_valid")
        intercept[IllegalArgumentException](SvCover(active, "check_valid"))
      }
    }
    SvExporter.emit(new InvalidNames)
  }

  test("invalid temporal bounds and unclocked properties fail at elaboration") {
    val err = intercept[IllegalArgumentException](SvExporter.emit(new SampleImpl with SvContract {
      SvEnsure(active.eventually)
    }))
    assert(err.getMessage.contains("require SvClocked"))
    class BoundsContract extends SampleImpl with SvContract {
      SvClocked(clock) {
        intercept[IllegalArgumentException](active.past(0))
        intercept[IllegalArgumentException](active.next(0))
        intercept[IllegalArgumentException](active.repeat(-1))
        intercept[IllegalArgumentException](active.repeat(0 to 2))
        intercept[IllegalArgumentException](active.within(0))
        intercept[IllegalArgumentException](active.after(-1, active))
        intercept[IllegalArgumentException](active.always(3 to 1))
        intercept[IllegalArgumentException](active.eventually(0 to 4 by 2))
        intercept[IllegalArgumentException](active.next.throughout(active.next))
        SvEnsure(active)
      }
    }
    SvExporter.emit(new BoundsContract)
  }

  test("clocked operators, DUT writes and hardware instances are rejected in invalid contexts") {
    intercept[IllegalArgumentException](SvExporter.emit(new SampleImpl with SvContract { SvEnsure(din.stable) }))
    intercept[IllegalArgumentException](SvExporter.emit(new SampleImpl with SvContract {
      SvAlwaysFF(clock) { data := SvFill0 }
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new SampleImpl with SvContract {
      SvModule(new SampleImpl)(_ => ())
    }))
  }
}
