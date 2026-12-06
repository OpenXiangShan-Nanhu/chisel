// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import java.net.URLClassLoader
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}
import org.scalatest.funsuite.AnyFunSuite
import scala.jdk.CollectionConverters._
import scala.sys.process.Process
import scala.util.Using

private[dsv] class FpvLeaf(val WIDTH: SvIntParam = 4) extends SvModule with SvExport {
  val out = SvIO(Output(SvBits(WIDTH)))
  val data = SvBits(WIDTH)
  data := SvFill1
  out := data
}

private[dsv] class FpvLeafE2E extends FpvLeaf with SvE2EContract {
  val N = SvLocalParam(WIDTH)
  val model = SvBits(N)
  model := SvFill1
  SvAssume(WIDTH > 0, "positive_width")
  SvEnsure(out === model, "check_model")
}

private[dsv] class FpvLeafInternal extends FpvLeaf with SvContract {
  SvAssume(data.orR, "valid_data")
  SvEnsure(out === data)
}

private[dsv] class FpvLeafTarget(width: Int = 16) extends FpvLeaf() with SvFpvTarget {
  def this() = this(32)
  override def fpvParamConfigs = Seq(Map("WIDTH" -> width), Map.empty[String, Any])
}

private[dsv] class FpvSub(val WIDTH: SvIntParam = 4, val ENABLE: SvBoolParam = true) extends SvModule with SvExport {
  val out = SvIO(Output(SvBits(WIDTH)))
  val leaf = SvModule(new FpvLeaf(WIDTH)) { m => out := m.out }
}

private[dsv] class FpvSubE2E extends FpvSub with SvE2EContract {
  SvEnsure(out.orR)
}

private[dsv] trait FpvMatrix extends SvFpvTarget { this: SvModule =>
  override def fpvParamConfigs =
    matrix("ENABLE" -> Seq(true, false), "WIDTH" -> Seq(4, 8)) ++
      Seq(Map("WIDTH" -> 4, "ENABLE" -> 1), Map("WIDTH" -> (BigInt(1) << 40)), Map.empty[String, Any])
}

private[dsv] class FpvSubTarget extends FpvSub() with FpvMatrix

private[dsv] object FpvOverrides extends scala.util.DynamicVariable[() => Seq[Map[String, Any]]](() => Nil)

private[dsv] class FpvSubOverrides extends FpvSub() with SvFpvTarget {
  override val fpvParamConfigs = FpvOverrides.value()
}

private[dsv] class FpvRouter(N: SvIntParam = 4, M: SvIntParam = 128)(
  val RC_TAB: SvBitsParam = SvBitsParam(N * M, SvFill0)
) extends SvModule with SvExport

private[dsv] class FpvRouterE2E extends FpvRouter()() with SvE2EContract {
  SvAssume(!SvIsUnknown(RC_TAB))
}

private[dsv] class FpvRouterTarget extends FpvRouter()() with SvFpvTarget {
  override def fpvParamConfigs = FpvOverrides.value()
}

private[dsv] class FpvWrapper extends SvModule {
  val sub = SvModule(new FpvSub)(_ => ())
}

private[dsv] class FpvTop(direct: Boolean = true) extends SvModule with SvExport {
  val out = SvIO(Output(SvBits(4)))
  val wrapper = SvModule(new FpvWrapper)(_ => ())
  if (direct) {
    val first = SvModule(new FpvLeaf)(m => out := m.out)
    val second = SvModule(new FpvLeaf)(_ => ())
  } else out := SvFill1
}

private[dsv] class FpvTopContract extends FpvTop with SvUnprovenContract {
  SvEnsure(out.andR, "all_set")
  SvCover(out.orR, "any_set")
}

private[dsv] class FpvTopTarget extends FpvTop with SvFpvTarget

class DsvContractSpec extends AnyFunSuite {
  class SampleImpl(protected val WIDTH: SvIntParam = 8, private val UNUSED: SvIntParam = 5)
      extends SvModule with SvExport {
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
      SvAssume(SvWhen(active.rose)(din.orR))
      SvEnsure(SvWhenNext(!active)(held || !data.orR))
      SvCover(active.fell)
    }
  }

  test("E2E contracts reject internal declarations, named wires and DUT localparams including port widths") {
    class Internal extends SampleImpl with SvE2EContract { SvEnsure(data.orR) }
    class Named extends SampleImpl with SvE2EContract { SvEnsure(active) }
    class Local extends SampleImpl with SvE2EContract { SvEnsure(SIZE > 0) }
    class Width extends SampleImpl with SvE2EContract { SvEnsure(din.orR) }
    for (gen <- Seq(() => new Internal, () => new Named, () => new Local, () => new Width)) {
      val err = intercept[IllegalArgumentException](SvExporter.emit(gen(), fpv = true))
      assert(err.getMessage.contains("DUT ports and parameters"), err.getMessage)
    }
  }

  test("blackboxing swaps E2E assumptions and guarantees and suppresses consecutive covers together") {
    class Interface extends SampleImpl with SvE2EContract {
      SvClocked(clock) {
        SvAssume(!reset, "ready")
        SvEnsure(unused.orR, "valid")
        SvCover(reset)
        SvCover(!reset)
      }
    }
    val text = SvExporter.emit(new Interface, fpv = true).head.text
    val sv = text.replaceAll("\\s+", " ")
    val bbox = "DSV_FPV_BLACKBOX_SampleImpl"
    val ready = "property ( @(posedge clock) (!reset) );"
    val valid = "property ( @(posedge clock) (|unused) );"
    assert(sv.contains(s"`ifdef $bbox ready: assert $ready " +
      s"`elsif DSV_ENABLE_ASSUMPTION_SampleImpl ready: assume $ready `endif"), text)
    assert(sv.contains(s"`ifdef $bbox valid: assume $valid `else valid: assert $valid `endif"), text)
    assert(sv.contains(s"`ifndef $bbox cover property ( @(posedge clock) (reset) ); " +
      "cover property ( @(posedge clock) (!reset) ); `endif"), text)
    val standard = SvExporter.emit(new Interface).head.text.replaceAll("\\s+", " ")
    assert(standard.contains(s"ready: assert $ready"), standard)
    for (omitted <- Seq("DSV_", "assume", "valid", "cover", "unused", "UNUSED"))
      assert(!standard.contains(omitted), standard)
  }

  test("unproven contracts reject assumptions and E2E polarity swaps at construction") {
    val assume = intercept[IllegalArgumentException](SvExporter.emit(new SampleImpl with SvUnprovenContract {
      SvAssume("invalid", active)
    }))
    assert(assume.getMessage.contains("SvAssume") && assume.getMessage.contains("SvUnprovenContract"))
    val both = intercept[IllegalArgumentException] {
      SvExporter.emit(new SampleImpl with SvE2EContract with SvUnprovenContract)
    }
    assert(both.getMessage.contains("SvUnprovenContract") && both.getMessage.contains("SvE2EContract"))
  }

  test("an unproven contract is indexed and retains guarantees and covers with a separate FPV target") {
    withIndex() { (dir, index) =>
      assert(index.contractsOf(classOf[FpvTop]).map(_.moduleName) == Seq("FpvTopContract"))
      for (fpv <- Seq(false, true)) {
        val dut = SvExporter.exportIndexed(dir, Seq("FpvTop"), index, fpv = fpv).last.text
        assert(dut.contains("u_FpvTopContract") && !dut.contains("DSV_FPV_BLACKBOX_"), dut)
        val text = new String(Files.readAllBytes(dir.resolve("contract/FpvTopContract.sv")), UTF_8)
        assert(text.contains("all_set: assert final") && text.contains("any_set: cover final"), text)
        assert(!text.contains("DSV_") && !text.contains("assume"), text)
      }
    }
  }

  test("SvFpvOnly shares names and flattens nested scopes before grouping assumptions") {
    class Scoped extends SampleImpl with SvContract {
      val history = SvReg(SvBool())
      SvAlwaysFF(clock) {
        history := active
        SvFpvOnly { SvIf(reset) { history := unused.orR } }
      }
      SvFpvOnly {
        val history = SvReg(SvBool())
        SvAlwaysFF(clock) { history := unused.andR }
        SvEnsure(history, "fpv_history")
      }
      SvClocked(clock) {
        SvAssume(history, "first_check")
        SvFpvOnly {
          SvFpvOnly { SvAssume(unused.orR, "only_formal") }
        }
        SvAssume(active, "last_check")
        intercept[IllegalArgumentException](SvEnsure(active, "only_formal"))
      }
    }
    val standard = SvExporter.emit(new Scoped).head.text
    assert(standard.contains("history <= active;") && standard.contains("first_check: assert property"), standard)
    assert(standard.contains("last_check: assert property"), standard)
    for (omitted <- Seq("DSV_", "assume", "only_formal", "fpv_history", "history_1", "unused", "UNUSED", "reset"))
      assert(!standard.contains(omitted), standard)

    val fpv = SvExporter.emit(new Scoped, fpv = true).head.text
    assert(fpv.linesIterator.count(_.contains("DSV_ENABLE_ASSUMPTION_SampleImpl")) == 1, fpv)
    val text = fpv.filterNot(_.isWhitespace)
    for (part <- Seq("logichistory;", "logichistory_1;", "history_1<=&unused;", "history<=|unused;",
      "fpv_history:assertfinal(history_1)", "parameterintegerUNUSED=5", "inputwire[UNUSED-1:0]unused",
      "first_check:assumeproperty", "only_formal:assumeproperty", "last_check:assumeproperty"))
      assert(text.contains(part), fpv)
  }

  test("standard mode follows named property dependencies only from retained checks") {
    class NamedChecks extends SampleImpl with SvContract {
      SvClocked(clock) {
        val shared = SvProperty("shared_check", active)
        val derived = SvProperty("derived_check", shared.always)
        val discarded = SvProperty("discarded_check", unused.orR)
        SvEnsure(discarded)
        SvFpvOnly { SvAssume(discarded) }
        SvIfDef("CHECK_INPUT") { SvAssume(SvWhen(!reset)(derived), "input_check") }
        SvAssume(active.eventually(1 to 3), "bounded")
        SvCover(unused.orR)
      }
      SvAssume(active, "comb_check")
    }
    val text = SvExporter.emit(new NamedChecks).head.text
    for (part <- Seq("property shared_check;", "property derived_check;", "`ifdef CHECK_INPUT",
      "input_check: assert property", "comb_check: assert final", "`ifndef VERILATOR", "bounded: assert property"))
      assert(text.contains(part), text)
    for (omitted <- Seq("DSV_", "assume", "cover", "discarded_check", "unused", "UNUSED"))
      assert(!text.contains(omitted), text)
  }

  test("standard mode drops empty controls before capturing conditions and bounds but preserves computation") {
    class Conditional extends SampleImpl with SvContract {
      SvFor(0, WIDTH, name = "empty_loop") { i =>
        SvIf(WIDTH > 1, "empty_if") {
          SvIfDef("EMPTY_BRANCH") {
            SvEnsure(din(i))
            SvNewLine()
          }.SvElse { SvCover(data(i)) }
        }.SvElse { SvFpvOnly { SvAssume(active) } }
      }
      SvIfDef("KEEP_BRANCH") {
        SvIf(svBoolean(true), "keep_if") {
          SvCover(active)
        }.SvElse("model") {
          SvFor(0, 2, name = "keep_loop") { _ =>
            val sample = SvBool()
            sample := reset
            SvFpvOnly { SvEnsure(unused.orR) }
          }
        }
      }.SvElse { SvEnsure(active) }
      SvAssume(!reset)
    }
    val text = SvExporter.emit(new Conditional).head.text
    for (part <- Seq("KEEP_BRANCH", "keep_if", "model", "keep_loop", "assign sample = reset;", "`else"))
      assert(text.contains(part), text)
    for (omitted <- Seq("EMPTY_BRANCH", "empty_if", "empty_loop", "WIDTH", "SIZE", "din", "data", "active", "unused"))
      assert(!text.contains(omitted), text)
    val fpv = SvExporter.emit(new Conditional, fpv = true).head.text
    assert(fpv.contains("empty_loop") && fpv.contains("EMPTY_BRANCH") && fpv.contains("unused"), fpv)
  }

  test("direct standard emission skips contracts without retained checks and counts nested procedural assertions") {
    class Invariant extends SampleImpl with SvContract {
      val seen = SvReg(SvBool())
      SvAlwaysFF(clock) { seen := active }
      SvEnsure(seen)
      SvCover(active)
      SvFpvOnly { SvAssume(!reset) }
    }
    assert(SvExporter.emit(new Invariant).isEmpty)
    assert(SvExporter.emit(new Invariant, fpv = false).isEmpty)
    assert(SvExporter.emit(new Invariant, fpv = true).nonEmpty)
    class Procedural extends SampleImpl with SvContract {
      SvAlwaysFF(clock) {
        SvCase(reset) { SvDefault { SvAssert(active, "expected active") } }
      }
    }
    val text = SvExporter.emit(new Procedural).head.text
    assert(text.contains("expected active") && text.contains("case (reset)"), text)
    assert(text.contains("`ifndef PRINTF_COND_") && text.contains("`ifndef STOP_COND_"), text)
  }

  private def withIndex(omit: String = "")(testBody: (Path, SvIndex) => Unit): Unit = {
    val dir = chisel3.testing.HasTestingDirectory.temporary().getDirectory
    val classes = Paths.get(getClass.getProtectionDomain.getCodeSource.getLocation.toURI)
    SvIndex.main(Array(classes.toString, dir.toString))
    if (omit.nonEmpty) {
      val file = dir.resolve("META-INF/chisel3/dsv/factories.idx")
      val rows = Files.readAllLines(file, UTF_8).asScala.filterNot(_.startsWith(omit + "\t"))
      Files.write(file, rows.asJava, UTF_8)
    }
    Using.resource(new URLClassLoader(Array(dir.toUri.toURL), getClass.getClassLoader)) { loader =>
      testBody(dir, SvIndex.load(loader))
    }
  }

  test("FPV matrices accept zero axes and reject empty or duplicate axes") {
    class MatrixTarget extends SampleImpl with SvFpvTarget {
      assert(fpvParamConfigs.isEmpty)
      assert(matrix() == Seq(Map.empty))
      intercept[IllegalArgumentException](matrix("WIDTH" -> Nil))
      intercept[IllegalArgumentException](matrix("WIDTH" -> Seq(1), "WIDTH" -> Seq(2)))
    }
    circt.stage.ChiselStage.elaborate(new chisel3.RawModule {
      DsvContext.construct(new MatrixTarget)
    })
  }

  test("the index lists each FPV DUT once and keeps targets separate from exports and contracts") {
    withIndex() { (_, index) =>
      assert(index.modules.forall(_.factoryClass.endsWith("DsvExportFactory")))
      val fpv = index.fpvModules
      assert(fpv.map(_.fullName) == Seq(
        "chisel3.dsv.FpvLeaf", "chisel3.dsv.FpvRouter", "chisel3.dsv.FpvSub", "chisel3.dsv.FpvTop",
        "example.verilog.Switch"))
      assert(index.fpvTargetsOf(classOf[FpvSub]).map(_.moduleName) == Seq("FpvSubOverrides", "FpvSubTarget"))
      assert(index.contractsOf(classOf[FpvSub]).map(_.moduleName) == Seq("FpvSubE2E"))
      assert(fpv == index.modules.filter(index.hasFpvTargets))
      assert(fpv.forall(index.hasContracts))
    }
  }

  test("an empty FPV target selects defaults and emits just the DUT and its inline contract") {
    withIndex() { (dir, index) =>
      SvExporter.exportIndexed(dir, Seq("Switch"), index, fpv = true)
      def read(name: String): String = new String(Files.readAllBytes(dir.resolve(name)), UTF_8)
      assert(Files.size(dir.resolve("fpv_params.list")) == 0)
      assert(read("filelist.f") == "Switch.sv\n")
      assert(read("contract.f") == "contract/SwitchContract.sv\n")
      assert(!Files.exists(dir.resolve("bind")) && !Files.exists(dir.resolve("bind.f")))
      val dut = read("Switch.sv")
      assert(dut.contains("u_SwitchContract") && !dut.contains("SwitchFpv"), dut)
      assert(dut.contains("`ifdef DSV_ENABLE_CONTRACT") && !dut.contains("DSV_FPV_BLACKBOX_"), dut)
      Using.resource(Files.walk(dir)) { files =>
        assert(files.iterator.asScala.count(_.toString.endsWith(".sv")) == 2)
      }
    }
  }

  test("FPV export requires a target for every root even when the DUT has a contract") {
    withIndex() { (dir, index) =>
      val memory = index.select(Seq("MemoryImpl")).head
      assert(index.hasContracts(memory) && !index.hasFpvTargets(memory))
      val err = intercept[IllegalArgumentException] {
        SvExporter.exportIndexed(dir, Seq("FpvSub", "MemoryImpl"), index, fpv = true)
      }
      assert(err.getMessage.contains("MemoryImpl") && err.getMessage.contains("SvFpvTarget"), err.getMessage)
    }
  }

  test("FPV targets require a registered export and a direct contract even if a child has contracts") {
    for ((omit, missing) <- Seq("FpvSub" -> "SvExport", "FpvSubE2E" -> "SvContract")) {
      withIndex(omit) { (dir, index) =>
        val invalid = intercept[IllegalArgumentException](index.fpvModules)
        val err = intercept[IllegalArgumentException] {
          SvExporter.withContracts(dir, index, fpv = true) { SvExporter.emit(new FpvSub) }
        }
        for (e <- Seq(invalid, err)) {
          assert(e.getMessage.contains("FpvSub") && e.getMessage.contains(missing), e.getMessage)
        }
      }
    }
  }

  test("only FPV export writes unique parameter combinations in root and declaration order") {
    withIndex() { (dir, index) =>
      val file = dir.resolve("fpv_params.list")
      def lines = new String(Files.readAllBytes(file), UTF_8).linesIterator.toList
      val expected = List("WIDTH=4 ENABLE=1", "WIDTH=8 ENABLE=1", "WIDTH=4 ENABLE=0", "WIDTH=8 ENABLE=0",
        "WIDTH=1099511627776", "default")
      FpvOverrides.withValue(() => fail("Normal export constructed an FPV target")) {
        SvExporter.exportIndexed(dir, Seq("FpvSub"), index)
      }
      assert(!Files.exists(file))
      SvExporter.exportIndexed(dir, Seq("FpvSub"), index, fpv = true)
      assert(lines == expected)
      SvExporter.exportIndexed(dir, Seq("FpvSub", "FpvLeaf"), index, "rtl", fpv = true)
      assert(lines == expected :+ "WIDTH=16")
      SvExporter.exportIndexed(dir, Seq("MemoryImpl"), index, fpv = false)
      assert(lines == expected :+ "WIDTH=16")
    }
  }

  test("FPV export rejects unknown parameters and invalid bit and integer overrides") {
    withIndex() { (dir, index) =>
      for ((name, value) <- Seq[(String, Any)]("MISSING" -> 1, "ENABLE" -> 2, "ENABLE" -> BigInt(1),
        "WIDTH" -> true, "WIDTH" -> "4")) {
        FpvOverrides.withValue(() => Seq(Map(name -> value))) {
          val err = intercept[IllegalArgumentException](SvExporter.exportIndexed(dir, Seq("FpvSub"), index, fpv = true))
          assert(err.getMessage.contains(name), err.getMessage)
        }
      }
    }
  }

  test("E2E contracts capture the parameters used only in the packed table width") {
    withIndex() { (dir, index) =>
      SvExporter.exportIndexed(dir, Seq("FpvRouter"), index)
      val dut = dir.resolve("FpvRouter.sv")
      val contract = dir.resolve("contract/FpvRouterE2E.sv")
      def compact(file: Path): String = new String(Files.readAllBytes(file), UTF_8).filterNot(_.isWhitespace)
      val header = "parameterintegerN=4,parameterintegerM=128,parameterlogic[N*M-1:0]RC_TAB='0"
      assert(compact(contract).contains(s"moduleFpvRouterE2E#($header);"), compact(contract))
      assert(compact(dut).contains("FpvRouterE2E#(.N(N),.M(M),.RC_TAB(RC_TAB))u_FpvRouterE2E();"), compact(dut))
      val path = sys.env.get("PATH").toSeq.flatMap(_.split(java.io.File.pathSeparator))
      if (path.exists(p => Files.isExecutable(Paths.get(p, "verilator")))) {
        val args = Seq("verilator", "--lint-only", "-DDSV_ENABLE_CONTRACT", "--top-module", "FpvRouter",
          dut.toString, contract.toString)
        assert(Process(args, dir.toFile).! == 0)
      }
    }
  }

  test("FPV packed overrides preserve single-token literals and size large values to the table width") {
    withIndex() { (dir, index) =>
      def exportTables(values: Any*): Unit = FpvOverrides.withValue(() => values.map(v => Map("RC_TAB" -> v))) {
        SvExporter.exportIndexed(dir, Seq("FpvRouter"), index, fpv = true)
      }
      val bitmap = (BigInt(1) << 500) + 1
      val table = SvBitsParam.concat(256, Seq(2, 1))
      val expr = SvExpr.concat(Seq("ha".svb, "hx".svb))
      exportTables(7, BigInt(42), BigInt(1) << 31, bitmap, "512'habc", SvFill0, SvFill1, SvDontCare, "hff".svb,
        table, expr)
      val lines = Files.readAllLines(dir.resolve("fpv_params.list"), UTF_8).asScala.toList
      val expected = Seq("7", "42", "512'h80000000", s"512'h${bitmap.toString(16)}",
        "512'habc", "'0", "'1", "'x", "8'hff", "{256'h2,256'h1}", "{4'ha,4'hx}")
      assert(lines == expected.map("RC_TAB=" + _), lines)
      for (bad <- Seq[Any](-1, BigInt(-1), BigInt(1) << 512, "", "8'hff 1", "other".expr, true))
        intercept[IllegalArgumentException](exportTables(bad))
    }
  }

  test("FPV blackboxing excludes RTL and internal contracts but keeps the E2E instance") {
    withIndex() { (dir, index) =>
      def read(file: String): String = new String(Files.readAllBytes(dir.resolve(file)), UTF_8)
      val dut = SvExporter.withContracts(dir, index, fpv = true) { SvExporter.emit(new FpvLeaf).head.text }
      val guard = "`ifndef DSV_FPV_BLACKBOX_FpvLeaf"
      val sv = dut.trim.replaceAll("\\s+", " ")
      assert(dut.linesIterator.map(_.trim).filter(_.startsWith("`")).toList ==
        List(guard, "`ifdef DSV_ENABLE_CONTRACT", "`endif", "`endif", "`ifdef DSV_ENABLE_CONTRACT", "`endif"), dut)
      assert(sv.contains(s"output wire [WIDTH - 1:0] out ); $guard wire"), dut)
      assert(sv.contains("assign out = data; // Verification code `ifdef DSV_ENABLE_CONTRACT FpvLeafInternal #"), dut)
      assert(sv.contains("`endif `endif // Verification code `ifdef DSV_ENABLE_CONTRACT FpvLeafE2E #"), dut)
      assert(sv.endsWith("`endif endmodule"), dut)
      val e2e = read("contract/FpvLeafE2E.sv")
      assert(e2e.contains("localparam integer N = WIDTH;") && e2e.contains("check_model: assume final"), e2e)
      assert(!Files.exists(dir.resolve("bind")) && !Files.exists(dir.resolve("bind.f")))
    }
  }

  test("standard export groups surviving contracts and omits check-less definitions, instances and FPV files") {
    withIndex() { (dir, index) =>
      def read(file: String): String = new String(Files.readAllBytes(dir.resolve(file)), UTF_8)
      SvExporter.exportIndexed(dir, Seq("FpvSub"), index)
      val leaf = read("FpvLeaf.sv")
      assert(leaf.linesIterator.map(_.trim).filter(_.startsWith("`")).toList ==
        List("`ifdef DSV_ENABLE_CONTRACT", "`endif"), leaf)
      assert(leaf.contains("u_FpvLeafE2E") && leaf.contains("u_FpvLeafInternal"), leaf)
      val e2e = read("contract/FpvLeafE2E.sv")
      assert(e2e.contains("positive_width: assert final") && e2e.contains("assign model = '1;"), e2e)
      assert(!e2e.contains("DSV_") && !e2e.contains("check_model") && !e2e.contains("input wire"), e2e)
      assert(read("contract.f") == "contract/FpvLeafE2E.sv\ncontract/FpvLeafInternal.sv\n")
      val sub = read("FpvSub.sv")
      assert(!sub.contains("DSV_") && !sub.contains("Verification code") && !sub.contains("FpvSubE2E"), sub)
      for (file <- Seq("contract/FpvSubE2E.sv", "bbox.list", "fpv_params.list", "bind", "bind.f"))
        assert(!Files.exists(dir.resolve(file)), file)
      SvExporter.exportIndexed(dir, Seq("MemoryImpl"), index)
      assert(read("contract.f").isEmpty && !read("MemoryImpl.sv").contains("DSV_ENABLE_CONTRACT"))
      assert(!Files.exists(dir.resolve("contract/MemoryImpl_MemoryContract.sv")))
    }
  }

  test("a shared source cache keeps standard and FPV definitions distinct") {
    withIndex() { (dir, index) =>
      circt.stage.ChiselStage.elaborate(new chisel3.RawModule {
        def collect(fpv: Boolean): Seq[SvSource] = SvExporter.withContracts(dir, index, fpv) {
          SvExporter.collect(Seq(DsvContext.construct(new FpvLeaf)), dedup = DsvContext.contentDedup)
        }
        assert(!collect(fpv = false).head.text.contains("DSV_FPV_BLACKBOX_"))
        assert(collect(fpv = true).head.text.contains("DSV_FPV_BLACKBOX_FpvLeaf"))
        assert(collect(fpv = true).isEmpty)
      })
    }
  }

  test("bbox.list traverses wrappers, stops at E2E children and includes a shared leaf reached directly") {
    withIndex() { (dir, index) =>
      def frontier(root: => SvModule): String = {
        SvExporter.withContracts(dir, index, fpv = true) { chisel3.withModulePrefix("chip") { SvExporter.emit(root) } }
        new String(Files.readAllBytes(dir.resolve("bbox.list")), UTF_8)
      }
      assert(frontier(new FpvTop(direct = false)) == "chip_FpvSub\n")
      assert(frontier(new FpvTop) == "chip_FpvSub\nchip_FpvLeaf\n")
      assert(frontier(new FpvSub) == "chip_FpvLeaf\n")
      assert(frontier(new FpvLeaf).isEmpty)
    }
  }

  test("direct contract emission preserves sampled expressions and captures transitive width dependencies") {
    val source = SvExporter.emit(new SampleContract, fpv = true)
    assert(source.map(_.moduleName) == Seq("SampleContract"))
    val text = source.head.text.filterNot(_.isWhitespace)
    Seq("parameterintegerWIDTH=8", "localparamintegerSIZE=WIDTH+1", "inputwire[SIZE-1:0]data",
      "inputwireactive", "assumeproperty", "assertproperty", "coverproperty", "$past(data)",
      "$rose(active)", "$fell(active)", "|->", "|=>").foreach(s => assert(text.contains(s), text))
    assert(!text.contains("UNUSED") && !text.contains("unused") && !text.contains("always_ff"))
    assert(!text.contains("held"))
    assert(SvExporter.emit(new SampleImpl).map(_.moduleName) == Seq("SampleImpl"))
  }

  test("both label orders preserve sampled expressions and nested implications") {
    class ImplicationContract extends SampleImpl with SvContract {
      SvClocked(clock) {
        SvEnsure("check_active", active)
        SvEnsure(SvWhen(active)(din.orR), "check_input")
        SvEnsure("check_nested", SvWhen(active) { SvWhenNext(din.orR) { data.orR } })
        SvAssume(active, "assume_active")
        SvAssume("assume_input", SvWhen(active) { din.orR })
        SvCover(active, "cover_active")
        SvCover("cover_output", SvWhenNext(active) { data.orR })
      }
    }

    val text = SvExporter.emit(new ImplicationContract, fpv = true).head.text.filterNot(_.isWhitespace)
    def check(directive: String, body: String): Unit =
      assert(text.contains(s"${directive}property(@(posedgeclock)($body));"), text)
    check("check_active:assert", "active")
    check("check_input:assert", "(active)|->(|din)")
    check("check_nested:assert", "(active)|->((|din)|=>(|data))")
    check("assume_active:assume", "active")
    check("assume_input:assume", "(active)|->(|din)")
    check("cover_active:cover", "active")
    check("cover_output:cover", "(active)|=>(|data)")
  }

  class TemporalContract extends SampleImpl with SvContract {
    SvClocked(clock) {
      val a = active
      val b = din.orR
      val history: SvExpr = data.past(3)
      val burst: SvSequence = (a && b).past(3).repeat(4).step(b)
      val response: SvProperty = SvWhenNext(burst)(history === din)
      SvEnsure(response)
      SvAssume(SvWhen(a.stable)(b.changed))
      SvCover(a.repeat(2 to 5).step(3, b).step(0, a))
      SvCover(a.next.step(b.next(3)))
      SvCover(a.step(0, b))
      SvCover(a.step(1 to 3, b).within(5))
      SvCover(a.within(b.repeat(4)))
      SvEnsure(a.throughout(b.repeat(2)))
      SvEnsure(a.until(b))
      SvEnsure(a.sUntil(b))
      SvEnsure(SvWhen(a)(b.eventually))
      SvEnsure(SvWhen(a)(b.eventually(1 to 5)))
      SvEnsure(SvWhenNext(a)(b.always))
      SvEnsure(SvWhen(a)(b.always(0 to 2)))
      SvEnsure(SvWhen(a)(b.never))
    }
  }

  test("fluent sequences and properties preserve SVA grouping, ranges and sampled values") {
    val text = SvExporter.emit(new TemporalContract, fpv = true).head.text.filterNot(_.isWhitespace)
    Seq("($past(active&&|din,3))[*4]", "##1(|din)", "|=>($past(data,3)==din)",
      "($stable(active))|->($changed(|din))", "(active)[*2:5]", "##3(|din)", "##0(active)", "(active)##0(|din)",
      "1'b1##1(active)", "1'b1##3(|din)", "##[1:3]", "within(1'b1[*5])", "within((|din)[*4])",
      "(active)throughout((|din)[*2])", "(active)until(|din)", "(active)s_until(|din)",
      "s_eventually(|din)", "s_eventually[1:5](|din)", "always(|din)", "always[0:2](|din)",
      "always(not(|din))").foreach(s => assert(text.contains(s), s + " missing in " + text))
    assert(!text.contains("disableiff") && !text.contains("reset") && !text.contains("unused"))
  }

  test("throughout rejects a repeated sequence on the left even when the right side is sampled") {
    val err = intercept[IllegalArgumentException](SvExporter.emit(new SampleImpl with SvContract {
      SvClocked(clock) {
        val a = active
        val b = din.orR
        SvEnsure(b.repeat(2).throughout(a))
      }
    }))
    assert(err.getMessage == "throughout requires a sampled expression on the left")
  }

  test("SVA unsupported by Verilator is guarded while supported properties stay visible") {
    class VerilatorCompatibilityContract extends SampleImpl with SvUnprovenContract {
      SvClocked(clock) {
        SvEnsure(active.until(din.orR), "boolean_until")
        SvEnsure(active.eventually(1 to 3), "bounded_eventually")
        SvCover(active.step(1 to 3, active).within(4), "ranged_within")
        SvCover(active.repeat(2), "simple_repeat")
      }
    }

    val text = SvExporter.emit(new VerilatorCompatibilityContract, fpv = true).head.text
    assert(SvExporter.emit(new VerilatorCompatibilityContract).head.text == text)
    val guarded = "(?s)`ifndef VERILATOR(.*?)`endif".r.findAllMatchIn(text).map(_.group(1)).mkString
    assert(guarded.contains("bounded_eventually"), text)
    assert(guarded.contains("ranged_within"), text)
    assert(text.contains("boolean_until") && text.contains("simple_repeat"), text)
    assert(!guarded.contains("boolean_until") && !guarded.contains("simple_repeat"), text)
  }

  class LayoutContract extends SampleImpl with SvContract {
    val held = SvClocked(clock, reset) {
      SvProperty("p_hold", SvWhenNext(!active)(data.stable))
    }
    SvEnsure(held, "check_hold")
    SvAssume(held, "assume_hold")
    SvCover(held)
    SvClocked(clock, reset) {
      SvEnsure(active, "check_active")
      SvAssume(SvWhen(active)(din.orR), "valid_data")
      SvCover(active)
    }
    SvEnsure(active, "check_comb")
    SvAssume(active, "assume_comb")
    SvCover(active)
    SvEnsure(!active || data.orR)
  }

  test("concurrent and immediate contract directives use multiline expressions") {
    val text = SvExporter.emit(new LayoutContract, fpv = true).head.text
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
    val text = chisel3.withModulePrefix("chip") { SvExporter.emit(new LayoutContract, fpv = true).head.text }
    val guard = "`ifdef DSV_ENABLE_ASSUMPTION_chip_SampleImpl"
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
    val text = SvExporter.emit(new NestedContract, fpv = true).head.text
    val guard = "`ifdef DSV_ENABLE_ASSUMPTION_SampleImpl"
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
    val text = SvExporter.emit(new GeneratedContract, fpv = true).head.text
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
        intercept[IllegalArgumentException](active.step(-1, active))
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
