// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance, instantiable, public}
import chisel3.simulator.HasSimulator
import chisel3.simulator.scalatest.{ChiselSim, Cli}
import circt.stage.ChiselStage
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import org.scalatest.funsuite.AnyFunSuite

@instantiable
private[dsv] class DsvHierarchy extends RawModule {
  @public val in = IO(Input(UInt(2.W)))
  @public val out = IO(Output(UInt(1.W)))
  val leaf = Module(new SvOHToUInt())
  leaf.io.in.chisel := in
  out := leaf.io.out.chisel
}

class DsvIntegrationSpec extends AnyFunSuite with ChiselSim with Cli.Simulator {
  // Mill can run a matching suite in more than one fork.
  private lazy val simulationDir = super.buildDir.resolve(java.util.UUID.randomUUID().toString)
  override def buildDir: Path = simulationDir
  override protected def defaultCliSimulator = Some(HasSimulator.simulators.iverilog())

  test("Chisel uses the instance values for IntParams and port widths while SV keeps the defaults and deduplicates") {
    class Cell(val WIDTH: SvIntParam = 8, val ENABLE: SvBoolParam = true) extends SvModule {
      val out = SvIO(Output(SvBits(WIDTH)))
      out := SvMux(ENABLE, SvFill1, SvFill0)
      def instanceParams: Map[String, Param] = _params
    }
    val chirrtl = ChiselStage.emitCHIRRTL(new RawModule {
      val a = Module(new Cell(13, false))
      val b = Module(new Cell(5, true))
      assert(a.instanceParams == Map("WIDTH" -> IntParam(13), "ENABLE" -> IntParam(0)))
      assert(b.instanceParams == Map("WIDTH" -> IntParam(5), "ENABLE" -> IntParam(1)))
      assert(a.WIDTH.getVal == 13 && !a.ENABLE.getVal)
      assert(b.WIDTH.getVal == 5 && b.ENABLE.getVal)
      assert(a.out.chisel.getWidth == 13 && b.out.chisel.getWidth == 5)
    })
    assert(chirrtl.contains("parameter WIDTH = 13") && chirrtl.contains("parameter ENABLE = 0"), chirrtl)
    assert(chirrtl.contains("parameter WIDTH = 5") && chirrtl.contains("parameter ENABLE = 1"), chirrtl)
    val sv = ChiselStage.emitSystemVerilog(new RawModule {
      val outA = IO(Output(UInt(13.W)))
      val outB = IO(Output(UInt(5.W)))
      val a = Module(new Cell(13, false))
      val b = Module(new Cell(5, true))
      outA := a.out.chisel
      outB := b.out.chisel
    })
    val defs = "(?m)^\\s*module (Cell[\\w$]*)\\b".r.findAllMatchIn(sv).map(_.group(1)).toVector
    assert(defs == Seq("Cell"), defs)
    val exported = SvExporter.emit(new Cell(13, false)).head.text.filterNot(_.isWhitespace)
    assert(exported.contains("parameterintegerWIDTH=8,parameterbitENABLE=1'b1"), exported)
    assert(exported.contains("outputwire[WIDTH-1:0]out"), exported)
  }

  test("Chisel passes 512-bit router tables and fill literals through one parameterized SV definition") {
    val bitmap = (BigInt(1) << 511) | (BigInt(1) << 257) | (BigInt(1) << 64) | 0x42
    class RouterRc(N: SvIntParam = 2, M: SvIntParam = 32)(
      val RC_TAB: SvBitsParam = SvBitsParam(N * M, SvFill0)
    ) extends SvModule {
      val index = SvIO(Input(SvBits(SvLog2Ceil(N * M))))
      val hit = SvIO(Output(SvBool()))
      hit := RC_TAB(index)
      def instanceParams: Map[String, Param] = _params
    }
    class Top extends Module {
      val index = IO(Input(UInt(9.W)))
      val hit = IO(Output(Bool()))
      val zeros = IO(Output(Bool()))
      val ones = IO(Output(Bool()))
      val unknown = IO(Output(Bool()))
      def lookup(table: SvBitsParam, literal: String, expected: Option[BigInt]): Bool = {
        val router = Module(new RouterRc(4, 128)(table))
        assert(router.instanceParams == Map("N" -> IntParam(4), "M" -> IntParam(128), "RC_TAB" -> RawParam(literal)))
        assert(router.RC_TAB.getBigIntOpt == expected)
        assert(router.RC_TAB.getWidthExpr.value.contains(BigInt(512)))
        router.index := index
        router.hit.chisel
      }
      hit := lookup(bitmap, s"512'h${bitmap.toString(16)}", Some(bitmap))
      zeros := lookup(SvFill0, "'0", Some(BigInt(0)))
      ones := lookup(SvFill1, "'1", Some((BigInt(1) << 512) - 1))
      unknown := lookup(SvDontCare, "'x", None)
    }
    val sv = ChiselStage.emitSystemVerilog(new Top)
    val defs = "(?m)^\\s*module (RouterRc[\\w$]*)\\b".r.findAllMatchIn(sv).map(_.group(1)).toVector
    assert(defs == Seq("RouterRc"), defs)
    assert(sv.contains(s"512'h${bitmap.toString(16)}"), sv)
    simulate(new Top) { dut =>
      for (index <- 0 until 512) {
        dut.index.poke(index.U)
        dut.hit.expect(bitmap.testBit(index).B)
        dut.zeros.expect(false.B)
        dut.ones.expect(true.B)
      }
    }
  }

  test("Chisel passes concatenated and packed 4096-bit tables to one router definition") {
    val portMasks = Seq.tabulate(16)(i => (BigInt(1) << (240 + i)) | (BigInt(1) << i))
    val bitmap = portMasks.zipWithIndex.map { case (mask, i) => mask << (256 * i) }.sum
    val cat = portMasks.reverse.map(v => s"256'h${v.toString(16)}").mkString("{", ", ", "}")
    val hex = s"4096'h${bitmap.toString(16)}"

    class Router(RC_TAB: SvBitsParam = SvBitsParam(16 * 256, SvFill0)) extends SvModule {
      val offset = SvIO(Input(SvBits(12)))
      val mask = SvIO(Output(SvBits(256)))
      mask := RC_TAB.range(offset, 256)
      def instanceParams: Map[String, Param] = _params
    }
    class Top extends Module {
      val offset = IO(Input(UInt(12.W)))
      val fromParts = IO(Output(UInt(256.W)))
      val fromNumber = IO(Output(UInt(256.W)))
      val parts = Module(new Router(SvBitsParam.concat(256, portMasks.reverse)))
      val direct = Module(new Router(bitmap))
      assert(parts.instanceParams("RC_TAB") == RawParam(cat))
      assert(direct.instanceParams("RC_TAB") == RawParam(hex))
      parts.offset := offset
      direct.offset := offset
      fromParts := parts.mask.chisel
      fromNumber := direct.mask.chisel
    }
    val sv = ChiselStage.emitSystemVerilog(new Top)
    val defs = "(?m)^\\s*module (Router[\\w$]*)\\b".r.findAllMatchIn(sv).map(_.group(1)).toVector
    assert(defs == Seq("Router"), defs)
    assert(sv.contains(cat) && sv.contains(hex), sv)
    simulate(new Top) { dut =>
      for ((mask, port) <- portMasks.zipWithIndex) {
        dut.offset.poke((port * 256).U)
        dut.fromParts.expect(mask.U)
        dut.fromNumber.expect(mask.U)
      }
    }
  }

  test("Chisel rejects symbolic packed arguments even when the referenced parameter has a Scala value") {
    class Cell(val P: SvBitsParam = "hff".svb) extends SvModule {
      val pin = SvIO(Output(SvBits(8)))
      val named = P ^ 1.svb(8)
      pin := named
      val slice = SvBitsParam(4, P.range(0, 4))
    }
    for (select <- Seq[Cell => SvExpr](_.P, _.pin, _.named, _.slice)) {
      val err = intercept[IllegalArgumentException] {
        ChiselStage.emitCHIRRTL(new RawModule {
          val a = Module(new Cell())
          val b = Module(new Cell(select(a)))
        })
      }
      assert(err.getMessage.contains("Symbolic parameter P at Chisel boundary"), err.getMessage)
    }
  }

  test("SvExtModule accepts sized and numeric packed parameters in DSV and Chisel") {
    class External(W: SvIntParam = 8)(P: SvBitsParam = SvBitsParam(W, SvDontCare)) extends SvExtModule {
      def instanceParams: Map[String, Param] = _params
    }
    val sources = SvExporter.emit(new SvModule {
      val u = SvModule(new External(16)(255))(_ => ())
    })
    assert(sources.size == 1)
    val text = sources.head.text.filterNot(_.isWhitespace)
    assert(text.contains("External#(.W(16),.P(16'hff))u"), text)
    ChiselStage.emitCHIRRTL(new RawModule {
      val a = Module(new External(8)("ha5".svb))
      val b = Module(new External(1)(1))
      assert(a.instanceParams("P") == RawParam("8'ha5"))
      assert(b.instanceParams("P") == RawParam("1'b1"))
    })
  }

  test("SvExtModule registers unused constructor parameters without adding statements") {
    class External(WIDTH: SvIntParam = 8, ENABLE: SvBoolParam = true) extends SvExtModule
    val sources = SvExporter.emit(new SvModule {
      val u_external = SvModule(new External(12, false))(_ => ())
    })
    assert(sources.size == 1)
    val text = sources.head.text.filterNot(_.isWhitespace)
    assert(text.contains("External#(.WIDTH(12),.ENABLE(1'b0))u_external"), text)
  }

  test("casez selects wildcard and multi-pattern branches, including nested priority matches") {
    class Decoder extends SvModule {
      val sel = SvIO(Input(SvBits(4)))
      val out = SvIO(Output(SvBits(2)))
      val decoded = SvWire(SvBits(2))
      out := decoded

      SvAlwaysComb {
        SvCaseZ(sel, SvCaseZ.unique) {
          SvIs("b1???".svb) {
            SvCaseZ(sel(1, 0), SvCaseZ.priority) {
              SvIs("b11".svb) { decoded := 3.svb(2) }
              SvIs("b1?".svb) { decoded := 2.svb(2) }
              SvDefault { decoded := 1.svb(2) }
            }
          }
          SvIs("b01??".svb, "b001?".svb) { decoded := 2.svb(2) }
          SvDefault { decoded := 0.svb(2) }
        }
      }
    }

    class Top extends Module {
      val sel = IO(Input(UInt(4.W)))
      val out = IO(Output(UInt(2.W)))
      val decoder = Module(new Decoder)
      decoder.sel.chisel := sel
      out := decoder.out.chisel
    }

    simulate(new Top) { dut =>
      val expected = Seq(0, 0, 2, 2, 2, 2, 2, 2, 1, 1, 2, 3, 1, 1, 2, 3)
      for ((value, sel) <- expected.zipWithIndex) {
        dut.sel.poke(sel.U)
        dut.out.expect(value.U)
      }
    }
  }

  test("raw SvModule inline source works in Chisel and standalone export") {
    val source = """module RawInlineAdd #(parameter WIDTH = 8, parameter TAG = "ok") (
                   |  input [WIDTH-1:0] io_in, output [WIDTH-1:0] io_out
                   |);
                   |  assign io_out = io_in + 1'b1;
                   |endmodule
                   |""".stripMargin
    class RawInlineAdd extends SvModule(Map("WIDTH" -> IntParam(8), "TAG" -> StringParam("ok"))) {
      val io = IO(new Bundle {
        val in = Input(UInt(8.W))
        val out = Output(UInt(8.W))
      })
      setInline("RawInlineAdd.sv", source)
    }
    class Top extends Module {
      val in = IO(Input(UInt(8.W)))
      val out = IO(Output(UInt(8.W)))
      val add = Module(new RawInlineAdd)
      add.io.in := in
      out := add.io.out
    }
    val sv = ChiselStage.emitSystemVerilog(new Top)
    assert("(?m)^\\s*module RawInlineAdd\\b".r.findAllIn(sv).size == 1)
    assert(sv.contains("assign io_out = io_in + 1'b1;"))
    val exported = SvExporter.emit(new RawInlineAdd)
    assert(exported.map(src => (src.moduleName, src.fileName, src.text)) == Seq(("RawInlineAdd", "RawInlineAdd.sv", source)))
    simulate(new Top) { dut =>
      dut.in.poke(41.U)
      dut.out.expect(42.U)
    }
  }

  test("pure external SvModule emits only an instantiation in Chisel") {
    class ExternalCell extends SvModule(Map("STYLE" -> StringParam("STD"))) {
      val in = IO(Input(UInt(8.W)))
      val out = IO(Output(UInt(8.W)))
    }
    class Top extends RawModule {
      val in = IO(Input(UInt(8.W)))
      val out = IO(Output(UInt(8.W)))
      val cell = Module(new ExternalCell)
      cell.in := in
      out := cell.out
    }
    val sv = ChiselStage.emitSystemVerilog(new Top)
    assert("""ExternalCell\s*#\(\s*\.STYLE\s*\(\s*"STD"\s*\)""".r.findFirstIn(sv).nonEmpty)
    assert("(?m)^\\s*module ExternalCell\\b".r.findFirstIn(sv).isEmpty)
    assert(SvExporter.emit(new ExternalCell).isEmpty)
  }

  test("resource and path sources work with Chisel FlatIO and Flipped") {
    class BlackBoxMinus(fromResource: Boolean) extends SvModule {
      val io = FlatIO(new Bundle {
        val in1 = Flipped(Output(UInt(16.W)))
        val in2 = Input(UInt(16.W))
        val out = Output(UInt(16.W))
      })
      if (fromResource) addResource("/chisel3/BlackBoxMinus.v")
      else addPath("src/test/resources/chisel3/BlackBoxMinus.v")
    }
    class Top(fromResource: Boolean) extends RawModule {
      val out = IO(Output(UInt(16.W)))
      val cell = Module(new BlackBoxMinus(fromResource))
      cell.io.in1 := 3.U
      cell.io.in2 := 4.U
      out := cell.io.out
    }
    for (fromResource <- Seq(true, false)) {
      assert(SvExporter.emit(new BlackBoxMinus(fromResource)).isEmpty)
      val sv = ChiselStage.emitSystemVerilog(new Top(fromResource))
      assert("(?m)^\\s*module BlackBoxMinus\\b".r.findAllIn(sv).size == 1)
      assert(sv.contains("assign out = in1 + in2;"))
    }
  }

  test("DSV parents that only instantiate DSV children still emit definitions") {
    class Child extends SvModule {
      SvInline("// child body")
    }
    class Parent extends SvModule {
      SvModule(new Child)(_ => ())
    }
    val sources = SvExporter.emit(new Parent)
    assert(sources.map(_.moduleName) == Seq("Child", "Parent"))
    assert(sources.last.text.contains("Child "))
    val sv = ChiselStage.emitSystemVerilog(new RawModule {
      val parent = Module(new Parent)
    })
    assert(sv.contains("module Parent"))
    assert(sv.contains("module Child"))
  }

  test("D1 queue accepts, holds, and dequeues a word") {
    simulate(new FastQueueD1(8)) { dut =>
      dut.io.enq.valid.poke(true.B)
      dut.io.enq.bits.poke(42.U)
      dut.io.deq.ready.poke(false.B)
      dut.io.enq.ready.expect(true.B)
      dut.clock.step()
      dut.io.enq.valid.poke(false.B)
      dut.io.deq.valid.expect(true.B)
      dut.io.deq.bits.expect(42.U)
      dut.io.count.expect(true.B)
      dut.io.deq.ready.poke(true.B)
      dut.clock.step()
      dut.io.deq.valid.expect(false.B)
    }
  }

  test("DN queue buffers through memory and preserves FIFO order") {
    simulate(new FastQueueDN(UInt(8.W), 5)) { dut =>
      dut.io.enq.valid.poke(true.B)
      dut.io.deq.ready.poke(false.B)
      for (word <- 16 until 21) {
        dut.io.enq.ready.expect(true.B)
        dut.io.enq.bits.poke(word.U)
        dut.clock.step()
      }
      dut.io.enq.ready.expect(false.B)
      dut.io.count.expect(5.U)
      dut.io.enq.valid.poke(false.B)
      dut.io.deq.ready.poke(true.B)
      for (word <- 16 until 21) {
        dut.io.deq.valid.expect(true.B)
        dut.io.deq.bits.expect(word.U)
        dut.clock.step()
      }
      dut.io.deq.valid.expect(false.B)
    }
  }

  test("SvOnehotChk and SvOnehot0Chk reject X and Z even with exactly one set bit") {
    // Generate four-state inputs in SystemVerilog so they survive the two-state Chisel test interface.
    val samples = Seq(
      // value, onehot, onehot0, unknown
      ("b0001", true,  true,  false),
      ("b00x1", false, false, true),
      ("b00z1", false, false, true),
      ("b0000", false, true,  false),
      ("b0011", false, false, false)
    )
    class OnehotChecks extends SvModule {
      val sel = SvIO(Input(SvBits(3)))
      val onehot = SvIO(Output(SvBool()))
      val onehot0 = SvIO(Output(SvBool()))
      val unknown = SvIO(Output(SvBool()))
      val ptr = SvWire(SvBits(4))
      SvAlwaysComb {
        SvCase(sel) {
          for (((bits, _, _, _), i) <- samples.zipWithIndex) {
            SvIs(i.svb(3)) { ptr := bits.svb }
          }
          SvDefault { ptr := SvDontCare }
        }
      }
      onehot := SvOnehotChk(ptr)
      onehot0 := SvOnehot0Chk(ptr)
      unknown := SvIsUnknown(ptr)
    }
    class Top extends Module {
      val sel = IO(Input(UInt(3.W)))
      val onehot = IO(Output(Bool()))
      val onehot0 = IO(Output(Bool()))
      val unknown = IO(Output(Bool()))
      val checks = Module(new OnehotChecks)
      checks.sel := sel
      onehot := checks.onehot
      onehot0 := checks.onehot0
      unknown := checks.unknown
    }
    simulate(new Top) { dut =>
      for (((bits, onehot, onehot0, unknown), i) <- samples.zipWithIndex) withClue(bits) {
        dut.sel.poke(i.U)
        dut.onehot.expect(onehot.B)
        dut.onehot0.expect(onehot0.B)
        dut.unknown.expect(unknown.B)
      }
    }
  }

  test("one-hot encoder uses concrete port widths for the supplied parameter") {
    class PassThrough extends SvModule {
      val in = SvIO(Input(SvBits(5)))
      val out = SvIO(Output(SvBits(5)))
      out := in
    }
    class Top extends Module {
      val in = IO(Input(UInt(5.W)))
      val out = IO(Output(UInt(3.W)))
      val next = IO(Output(UInt(3.W)))
      val isZero = IO(Output(Bool()))
      val pass = Module(new PassThrough)
      val encoder = Module(new SvOHToUInt(5))
      pass.in := in
      encoder.io.in := pass.out
      out := encoder.io.out
      next := encoder.io.out.chisel + 1.U
      isZero := 0.U === encoder.io.out
    }
    simulate(new Top) { dut =>
      for (i <- 0 until 5) {
        dut.in.poke((1 << i).U)
        dut.out.expect(i.U)
        dut.next.expect((i + 1).U)
        dut.isZero.expect((i == 0).B)
      }
    }
  }

  test("bit synchronizer honors asynchronous reset and delays by the configured stage count") {
    class Top extends Module {
      val in = IO(Input(Bool()))
      val out = IO(Output(Bool()))
      val core = Module(new SvBitSynchronizer(2, true, true))
      core.clock := clock
      core.reset := (!reset.asBool).asAsyncReset
      core.io.in := in
      out := core.io.out
    }
    simulate(new Top) { dut =>
      dut.in.poke(false.B)
      dut.out.expect(true.B)
      dut.clock.step()
      dut.out.expect(true.B)
      dut.clock.step()
      dut.out.expect(false.B)
    }
  }

  test("flat clock gate ports carry clock and test-enable signals") {
    class Top extends Module {
      val enable = IO(Input(Bool()))
      val testEnable = IO(Input(Bool()))
      val clockIn = IO(Input(Bool()))
      val out = IO(Output(Bool()))
      val gate = Module(new ClockGate)
      gate.io.TE := testEnable
      gate.io.E := enable
      gate.io.CK := clockIn.asClock
      out := gate.io.Q.asBool
      val testClock = IO(Output(Clock()))
      testClock := gate.io.TE.asClock
    }
    simulate(new Top) { dut =>
      dut.clockIn.poke(false.B)
      dut.enable.poke(false.B)
      dut.testEnable.poke(false.B)
      dut.clock.step()
      dut.clockIn.poke(true.B)
      dut.out.expect(false.B)
      dut.testEnable.poke(true.B)
      dut.out.expect(false.B)
      dut.clockIn.poke(false.B)
      dut.clock.step()
      dut.clockIn.poke(true.B)
      dut.out.expect(true.B)
    }
  }

  test("module prefixes propagate to nested SV definitions and survive fresh elaborations") {
    val a = withModulePrefix("soc") { SvExporter.emit(new SvFastQueueD1()) }
    assert(a.map(_.moduleName) == Seq("soc_SvOHToUInt", "soc_SvFastQueueD1"))
    assert(a.last.text.contains("soc_SvOHToUInt #("))
    val b = SvExporter.emit(new SvFastQueueD1())
    assert(b.map(_.moduleName) == Seq("SvOHToUInt", "SvFastQueueD1"))
    assert(b == SvExporter.emit(new SvFastQueueD1(9, false, true, true)))
  }

  test("optional bundle ports and empty bundles elaborate through firtool") {
    val sv = ChiselStage.emitSystemVerilog(new RawModule {
      val in = IO(Input(Bool()))
      val out = IO(Output(UInt(2.W)))
      val cell = Module(new SvOptionalPorts)
      assert(cell.grouped.chisel.elements.keySet == Set("in", "out"))
      assert(cell.flat.chisel.elements.keySet == Set("in", "out"))
      assert(cell.emptyGrouped.chisel.elements.isEmpty)
      assert(cell.emptyFlat.chisel.elements.isEmpty)
      cell.grouped.in.get.chisel := in
      cell.flat.in.get.chisel := in
      out := chisel3.util.Cat(cell.grouped.out.get.chisel, cell.flat.out.get.chisel)
    })
    assert(sv.contains("assign grouped_out = grouped_in;"))
    assert(sv.contains("assign out         = in;"))
    Seq("missing", "metadata", "absent", "emptyGrouped", "emptyFlat").foreach { name =>
      assert(!sv.contains(name))
    }
  }

  test("asSvBits reads and writes packed and unpacked arrays with lane zero at the LSB") {
    class Codec(N: SvIntParam = 4, W: SvIntParam = 8) extends SvModule {
      val clock = SvIO(Input(SvClock()))
      val in = SvIO(Input(SvBits(N * W)))
      val out = SvIO(Output(SvBits(N * W)))
      val tap = SvIO(Output(SvBool()))
      val mem = SvReg(SvMem(N, SvBits(W)))
      val vec = SvVec(N, SvBits(W))
      def bits(data: SvData): SvExpr = data.asSvBits
      SvAlwaysFF(clock) { bits(mem) := bits(in) }
      SvFor(0, N, name = "gen_reverse") { i => vec(i) := mem(N - 1 - i) }
      bits(out) := bits(vec)
      bits(tap) := bits(mem)(6)
    }
    class Top extends Module {
      val in = IO(Input(UInt(15.W)))
      val out = IO(Output(UInt(15.W)))
      val tap = IO(Output(Bool()))
      val codec = Module(new Codec(3, 5))
      codec.clock := clock
      codec.in := in
      out := codec.out
      tap := codec.tap
    }
    simulate(new Top) { dut =>
      for (x <- Seq(0, 0x7fff, 0x1234) ++ (0 until 15).map(1 << _)) {
        dut.in.poke(x.U)
        dut.clock.step()
        dut.out.expect((((x & 31) << 10) | (x & 0x3e0) | (x >> 10)).U)
        dut.tap.expect(((x & 64) != 0).B)
      }
    }
  }

  test("SvBundle asSvBits packs and unpacks in Chisel Bundle.asUInt order") {
    class Packet extends Bundle {
      val addr = UInt(3.W)
      val payload = new Bundle {
        val data = UInt(4.W)
        val flag = Bool()
      }
    }
    class SvPacket(width: SvIntExpr) extends SvBundle {
      val addr = SvBits(3)
      val payload = new SvBundle {
        val data = SvBits(width)
        val absent = Option.when(false)(SvBits(2))
        val flag = Some(SvBool())
      }
    }
    class Codec(DATA_WIDTH: SvIntParam = 16) extends SvModule {
      val in = SvIO(Input(new SvPacket(DATA_WIDTH)))
      val out = SvIO(Output(new SvPacket(DATA_WIDTH)))
      val wordIn = SvIO(Input(SvBits(out.getWidth)))
      val wordOut = SvIO(Output(SvBits(in.getWidth)))
      wordOut := in.asSvBits
      out.asSvBits := wordIn
    }
    class Top extends Module {
      val in = IO(Input(new Packet))
      val out = IO(Output(new Packet))
      val reference = IO(Output(UInt(8.W)))
      val word = IO(Output(UInt(8.W)))
      val codec = Module(new Codec(4))
      assert(codec.in.getWidth.size == in.getWidth)
      assert(codec.out.getWidth.size == codec.out.chisel.getWidth)
      assert(SvRenderer.expr(codec.in.getWidth) == "3 + DATA_WIDTH + 1")
      // Icarus can optimize concatenations of undriven top-level VPI inputs to Z.
      val packet = RegNext(in)
      codec.in.addr := packet.addr
      codec.in.payload.data := packet.payload.data
      codec.in.payload.flag.get := packet.payload.flag
      reference := packet.asUInt
      word := codec.wordOut
      // Drive unpacking from Chisel so inverse ordering errors cannot cancel out.
      codec.wordIn := packet.asUInt
      out.addr := codec.out.addr
      out.payload.data := codec.out.payload.data
      out.payload.flag := codec.out.payload.flag.get
    }
    simulate(new Top) { dut =>
      for (addr <- 0 until 8; data <- 0 until 16; flag <- Seq(false, true)) {
        dut.in.addr.poke(addr.U)
        dut.in.payload.data.poke(data.U)
        dut.in.payload.flag.poke(flag.B)
        dut.clock.step()
        dut.reference.expect(((addr << 5) | (data << 1) | (if (flag) 1 else 0)).U)
        dut.word.expect(dut.reference.peek())
        dut.out.addr.expect(addr.U)
        dut.out.payload.data.expect(data.U)
        dut.out.payload.flag.expect(flag.B)
      }
    }
  }

  test("bundle memories retain independent writes and pack generated child outputs in lane order") {
    class Entry extends SvBundle {
      val data = SvBits(7)
      val valid = SvBool()
    }
    class Lane extends SvModule {
      val in = SvIO(Input(new Entry))
      val out = SvIO(Output(new Entry))
      out.data := ~in.data
      out.valid := in.valid
    }
    class Bank(DEPTH: SvIntParam = 4) extends SvModule {
      val clock = SvIO(Input(SvClock()))
      val wptr = SvIO(Input(SvBits(2)))
      val rptr = SvIO(Input(SvBits(2)))
      val word = SvIO(Input(SvBits(8)))
      val read = SvIO(Output(SvBits(8)))
      val lanes = SvIO(Output(SvBits(DEPTH * 8)))
      val entries_q = SvReg(SvMem(DEPTH, new Entry))
      val responses = SvMem(DEPTH, new Entry)
      val copies = SvVec(DEPTH, new Entry)
      SvAlwaysFF(clock) {
        entries_q(wptr).asSvBits := word
      }
      read := entries_q(rptr).asSvBits
      SvFor(0, DEPTH, name = "gen_lane") { i =>
        SvModule(new Lane) { child =>
          child.in.data := entries_q(i).data
          child.in.valid := entries_q(i).valid
          responses(i).data := child.out.data
          responses(i).valid := child.out.valid
        }
        copies(i).asSvBits := responses(i).asSvBits
        lanes.range(i * 8, 8) := copies(i).asSvBits
      }
    }
    class Top extends Module {
      val wptr = IO(Input(UInt(2.W)))
      val rptr = IO(Input(UInt(2.W)))
      val word = IO(Input(UInt(8.W)))
      val read = IO(Output(UInt(8.W)))
      val lanes = IO(Output(UInt(32.W)))
      val bank = Module(new Bank)
      bank.clock := clock
      bank.wptr := wptr
      // Icarus folds an undriven VPI input to Z when extending the memory read index.
      bank.rptr := RegNext(rptr)
      bank.word := word
      read := bank.read
      lanes := bank.lanes
    }
    simulate(new Top) { dut =>
      val words = Array.fill(4)(0)
      val writes = Seq(2 -> 0x81, 0 -> 0xaa, 3 -> 0x01, 1 -> 0x56, 2 -> 0x3c, 0 -> 0xff)
      for (((addr, value), cycle) <- writes.zipWithIndex) {
        dut.wptr.poke(addr.U)
        dut.word.poke(value.U)
        dut.rptr.poke(addr.U)
        dut.clock.step()
        words(addr) = value
        dut.read.expect(value.U)
        if (cycle >= words.length - 1) {
          val packed = words.indices.map(i => BigInt(words(i) ^ 0xfe) << (8 * i)).sum
          dut.lanes.expect(packed.U)
        }
      }
      for (i <- words.indices) {
        dut.rptr.poke(i.U)
        dut.clock.step()
        dut.read.expect(words(i).U)
      }
    }
  }

  test("flattened arrays transfer lanes through recursive registers and generated child slices") {
    class Payload(width: SvIntExpr) extends SvBundle {
      val data = SvBits(width)
      val flag = SvBool()
    }
    class Lane extends SvModule {
      val a = SvIO(Input(SvBits(8)))
      val y = SvIO(Output(SvBits(8)))
      y := ~a
    }
    class Bank(N: SvIntParam = 4, W: SvIntParam = 16) extends SvModule {
      val clock = SvIO(Input(SvClock()))
      val sel = SvIO(Input(SvBits(2)))
      val io = SvIO(new SvBundle {
        val stream = Flipped(SvMem(N, SvDecoupled(new Payload(W))))
        val matrix = Input(SvMem(2, SvVec(N, SvBits(W))))
        val inverted = Output(SvVec(N, SvBits(W)))
        val picked = Output(SvBits(W))
      })
      val out = SvFlatIO(Output(SvMem(N, new Payload(W))))
      val first = SvIO(Output(SvMem(1, SvBits(W))))
      val enabled = SvFlatIO(Input(SvVec(1, SvBool())))
      class Outer extends SvBundle {
        val lanes = SvVec(2, SvBits(W))
        val table = SvMem(2, new Payload(W))
        val saved = new Payload(W)
      }
      val bank = SvReg(SvMem(N, new Outer))
      SvAlwaysFF(clock) {
        SvFor(0, N) { i =>
          bank(i).saved.asSvBits := io.stream(i).bits.asSvBits
          SvFor(0, 2) { j =>
            bank(i).lanes(j) := io.matrix(j)(i)
            bank(i).table(j).data := io.matrix(j)(i) ^ io.stream(i).bits.data
            bank(i).table(j).flag := io.stream(i).valid && enabled(0)
          }
        }
      }
      SvFor(0, N) { i =>
        io.stream(i).ready := bank(i).table(0).flag
        out(i).data := bank(i).table(1).data ^ bank(i).lanes(0)
        out(i).flag := bank(i).saved.flag
        SvModule(new Lane) { m =>
          m.a := io.stream(i).bits.data
          io.inverted(i) := m.y
        }
      }
      SvModule(new Lane) { m =>
        m.a := io.matrix(0)(0)
        first(0) := m.y
      }
      io.picked := bank(sel).saved.data ^ io.matrix(1)(sel)
    }
    class Top extends Module {
      val sel = IO(Input(UInt(2.W)))
      val data = IO(Input(UInt(24.W)))
      val flag = IO(Input(UInt(3.W)))
      val valid = IO(Input(UInt(3.W)))
      val matrix = IO(Input(UInt(48.W)))
      val enabled = IO(Input(UInt(1.W)))
      val ready = IO(Output(UInt(3.W)))
      val result = IO(Output(UInt(24.W)))
      val flags = IO(Output(UInt(3.W)))
      val picked = IO(Output(UInt(8.W)))
      val inverted = IO(Output(UInt(24.W)))
      val first = IO(Output(UInt(8.W)))
      val core = Module(new Bank(3, 8))
      core.clock := clock
      core.sel := RegNext(sel)
      core.enabled := enabled
      assert(core.enabled.chisel.getWidth == 1)
      assert(core.io.matrix.chisel.getWidth == 48)
      val stream = core.io.stream.chisel
      val bits = stream("bits").asInstanceOf[SvRecord]
      def uint(record: SvRecord, name: String, width: Int): UInt = {
        val port = record(name).asInstanceOf[UInt]
        assert(port.getWidth == width && !port.isInstanceOf[Bool])
        port
      }
      uint(stream, "valid", 3) := valid
      uint(bits, "data", 24) := data
      uint(bits, "flag", 3) := flag
      core.io.matrix := matrix
      ready := uint(stream, "ready", 3)
      result := uint(core.out.chisel, "data", 24)
      flags := uint(core.out.chisel, "flag", 3)
      picked := core.io.picked
      inverted := core.io.inverted
      first := core.first
    }
    simulate(new Top) { dut =>
      for (i <- 0 until 6) {
        val data = 0x985624 ^ (0x10203 * i)
        val lo = 0x21c3ab + i
        val hi = 0x4d07e8 - i
        val valid = (i + 2) & 7
        val enabled = i % 2
        dut.sel.poke((i % 3).U)
        dut.data.poke(data.U)
        dut.flag.poke((i ^ 7).U)
        dut.valid.poke(valid.U)
        dut.matrix.poke(((BigInt(hi) << 24) | lo).U)
        dut.enabled.poke(enabled.U)
        dut.clock.step()
        dut.ready.expect((valid * enabled).U)
        dut.flags.expect((i ^ 7).U)
        dut.result.expect((data ^ hi ^ lo).U)
        dut.picked.expect((((data ^ hi) >> (8 * (i % 3))) & 255).U)
        dut.inverted.expect((data ^ 0xffffff).U)
        dut.first.expect(((~lo) & 255).U)
      }
    }
  }

  test("SvDecoupled with SvBundle payload elaborates and simulates through Chisel") {
    class Packet extends SvBundle {
      val addr = SvBits(8)
      val write = SvBool()
    }
    class Forward extends SvModule {
      val in = SvIO(Flipped(SvDecoupled(new Packet)))
      val out = SvIO(SvDecoupled(new Packet))
      out.valid := in.valid
      out.bits.addr := in.bits.addr + 1.svb(8)
      out.bits.write := !in.bits.write
      in.ready := out.ready
    }
    class Top extends Module {
      val inValid = IO(Input(Bool()))
      val inAddr = IO(Input(UInt(8.W)))
      val inWrite = IO(Input(Bool()))
      val inReady = IO(Output(Bool()))
      val outValid = IO(Output(Bool()))
      val outAddr = IO(Output(UInt(8.W)))
      val outWrite = IO(Output(Bool()))
      val outReady = IO(Input(Bool()))

      val fwd = Module(new Forward)
      fwd.in.valid := inValid
      fwd.in.bits.addr := inAddr
      fwd.in.bits.write := inWrite
      inReady := fwd.in.ready
      outValid := fwd.out.valid
      outAddr := fwd.out.bits.addr
      outWrite := fwd.out.bits.write
      fwd.out.ready := outReady
    }
    simulate(new Top) { dut =>
      dut.inValid.poke(true.B)
      dut.inAddr.poke(0x2a.U)
      dut.inWrite.poke(false.B)
      dut.outReady.poke(true.B)
      dut.inReady.expect(true.B)
      dut.outValid.expect(true.B)
      dut.outAddr.expect(0x2b.U)
      dut.outWrite.expect(true.B)
    }
  }

  test("SvValid binds SvBundle payloads through SvIO and SvFlatIO in Chisel") {
    class Packet extends SvBundle {
      val addr = SvBits(8)
      val write = SvBool()
    }
    class Forward extends SvModule {
      val in = SvIO(Flipped(SvValid(new Packet)))
      val out = SvFlatIO(SvValid(new Packet))
      out.valid := in.valid
      out.bits.addr := in.bits.addr + 1.svb(8)
      out.bits.write := !in.bits.write
    }
    class Top extends Module {
      val inValid = IO(Input(Bool()))
      val inAddr = IO(Input(UInt(8.W)))
      val inWrite = IO(Input(Bool()))
      val outValid = IO(Output(Bool()))
      val outAddr = IO(Output(UInt(8.W)))
      val outWrite = IO(Output(Bool()))

      val fwd = Module(new Forward)
      assert(fwd.in.chisel.elements.keySet == Set("valid", "bits"))
      assert(fwd.out.chisel.elements.keySet == Set("valid", "bits"))
      fwd.in.valid.chisel := inValid
      fwd.in.bits.addr.chisel := inAddr
      fwd.in.bits.write.chisel := inWrite
      outValid := fwd.out.valid.chisel
      outAddr := fwd.out.bits.addr.chisel
      outWrite := fwd.out.bits.write.chisel
    }
    simulate(new Top) { dut =>
      dut.inValid.poke(true.B)
      dut.inAddr.poke(0x2a.U)
      dut.inWrite.poke(false.B)
      dut.outValid.expect(true.B)
      dut.outAddr.expect(0x2b.U)
      dut.outWrite.expect(true.B)
      dut.inValid.poke(false.B)
      dut.outValid.expect(false.B)
    }
  }

  test("SvBundle <> carries nested payloads and backpressure through DSV and Chisel instances") {
    class Packet(width: SvIntExpr) extends SvBundle {
      val data = SvBits(width)
      val tag = Some(SvBits(3))
      val absent = Option.when(false)(SvBool())
    }
    class Link(width: SvIntExpr) extends SvBundle {
      val stream = SvDecoupled(new Packet(width))
      val status = Some(SvValid(SvBool()))
    }
    class Stage(BYTES: SvIntParam = 2) extends SvModule {
      val in = SvIO(Flipped(new Link(BYTES * 8)))
      val out = SvIO(new Link(BYTES * 8))
      out.stream.valid := in.stream.valid
      out.stream.bits.data := in.stream.bits.data + 1.svb(8)
      out.stream.bits.tag.get := in.stream.bits.tag.get
      in.stream.ready := out.stream.ready
      out.status.get <> in.status.get
    }
    class Pair extends SvModule {
      val in = SvIO(Flipped(new Link(8)))
      val out = SvIO(new Link(8))
      val link = new Link(8)
      val first = SvModule(new Stage(1)) { child =>
        in <> child.in
        link <> child.out
      }
      val second = SvModule(new Stage(1)) { child =>
        child.in <> link
        child.out <> out
      }
    }
    class Top extends Module {
      val valid = IO(Input(Bool()))
      val ready = IO(Input(Bool()))
      val data = IO(Input(UInt(8.W)))
      val tag = IO(Input(UInt(3.W)))
      val outValid = IO(Output(Bool()))
      val inReady = IO(Output(Bool()))
      val outData = IO(Output(UInt(8.W)))
      val outTag = IO(Output(UInt(3.W)))
      val statusValid = IO(Output(Bool()))
      val statusBits = IO(Output(Bool()))
      val a = Module(new Pair)
      val b = Module(new Pair)
      a.out <> b.in
      a.in.stream.valid := valid
      a.in.stream.bits.data := data
      a.in.stream.bits.tag.get := tag
      a.in.status.get.valid := !valid
      a.in.status.get.bits := ready
      b.out.stream.ready := ready
      inReady := a.in.stream.ready
      outValid := b.out.stream.valid
      outData := b.out.stream.bits.data
      outTag := b.out.stream.bits.tag.get
      statusValid := b.out.status.get.valid
      statusBits := b.out.status.get.bits
    }
    simulate(new Top) { dut =>
      for (valid <- Seq(false, true); ready <- Seq(false, true)) {
        dut.valid.poke(valid.B)
        dut.ready.poke(ready.B)
        dut.data.poke(37.U)
        dut.tag.poke(5.U)
        dut.inReady.expect(ready.B)
        dut.outValid.expect(valid.B)
        dut.outData.expect(41.U)
        dut.outTag.expect(5.U)
        dut.statusValid.expect((!valid).B)
        dut.statusBits.expect(ready.B)
      }
    }
  }

  test("firtool emits one definition per specialized content, with or without a module prefix") {
    class Top(prefix: String) extends RawModule {
      val out = IO(Output(UInt(4.W)))
      withModulePrefix(prefix) {
        val a0 = Module(new SvSpecializedCell(false))
        val a1 = Module(new SvSpecializedCell(false))
        val b0 = Module(new SvSpecializedCell(true))
        val b1 = Module(new SvSpecializedCell(true))
        out := chisel3.util.Cat(a0.out.chisel, a1.out.chisel, b0.out.chisel, b1.out.chisel)
      }
    }
    for (prefix <- Seq("", "soc")) {
      val sv = ChiselStage.emitSystemVerilog(new Top(prefix))
      val stem = if (prefix.isEmpty) "" else s"${prefix}_"
      val leaf = s"${stem}SvSpecializedLeaf"
      val cell = s"${stem}SvSpecializedCell"
      for (name <- Seq(leaf, cell)) {
        val definitions = s"(?m)^\\s*module ($name[\\w$$]*)\\b".r.findAllMatchIn(sv).map(_.group(1)).toVector
        assert(definitions.sorted == Seq(name, s"${name}_1"))
      }
      for ((name, instance) <- Seq(cell -> "a0", cell -> "a1", s"${cell}_1" -> "b0", s"${cell}_1" -> "b1")) {
        assert(s"(?m)^\\s*$name\\s+$instance\\s*\\(".r.findFirstIn(sv).nonEmpty)
      }
      assert(sv.contains(s"$leaf leaf ("))
      assert(sv.contains(s"${leaf}_1 leaf ("))
    }
  }

  test("distinct same-named DSV definitions rename both module and file during Chisel elaboration") {
    class DynamicCell(state: Boolean) extends SvModule {
      val out = SvIO(Output(SvBool()))
      out := state.svb
    }
    val sv = ChiselStage.emitSystemVerilog(new RawModule {
      val out = IO(Output(UInt(3.W)))
      val a0 = Module(new DynamicCell(false))
      val a1 = Module(new DynamicCell(false))
      val b0 = Module(new DynamicCell(true))
      out := chisel3.util.Cat(a0.out.chisel, a1.out.chisel, b0.out.chisel)
    })
    val defs = "(?m)^\\s*module (DynamicCell[\\w$]*)\\b".r.findAllMatchIn(sv).map(_.group(1)).toVector
    assert(defs.sorted == Seq("DynamicCell", "DynamicCell_1"))
    assert("(?m)^\\s*DynamicCell\\s+a0\\s*\\(".r.findFirstIn(sv).nonEmpty)
    assert("(?m)^\\s*DynamicCell\\s+a1\\s*\\(".r.findFirstIn(sv).nonEmpty)
    assert("(?m)^\\s*DynamicCell_1\\s+b0\\s*\\(".r.findFirstIn(sv).nonEmpty)
  }

  test("an overridden defName can use the proposed name without recursion") {
    class CustomName extends SvModule {
      override protected[chisel3] def defName = s"${_proposedName}_custom"
      val out = SvIO(Output(SvBool()))
      out := true.svb
    }
    assert(SvExporter.emit(new CustomName).map(_.moduleName) == Seq("CustomName_custom"))
    val sv = ChiselStage.emitSystemVerilog(new RawModule {
      val out = IO(Output(Bool()))
      val customCell = Module(new CustomName)
      out := customCell.out.chisel
    })
    assert(sv.contains("module CustomName_custom"))
    assert(sv.contains("CustomName_custom customCell ("))
  }

  test("a dead first owner does not lose a live source used through Definition and Instance") {
    class Top extends RawModule {
      val in = IO(Input(UInt(2.W)))
      val out = IO(Output(UInt(1.W)))
      val unused = Module(new SvFastQueueD1())
      unused.clock.chisel := false.B.asClock
      unused.reset.chisel := false.B.asAsyncReset
      unused.io.enq.valid.chisel := false.B
      unused.io.enq.bits.chisel := 0.U
      unused.io.deq.ready.chisel := false.B
      val live = Instance(Definition(new DsvHierarchy))
      live.in := in
      out := live.out
    }
    val sv = ChiselStage.emitSystemVerilog(new Top)
    assert(sv.contains("module SvOHToUInt #("))
    assert("module SvOHToUInt #".r.findAllIn(sv).size == 1)
    assert(ChiselStage.emitSystemVerilog(new Top) == sv)
  }

  test("registry export is dependency-first, removes only listed stale files, and checks conflicts before writing") {
    val dir = Files.createTempDirectory("dsv-export")
    def read(path: Path): String = new String(Files.readAllBytes(path), UTF_8)
    val keep = Files.write(dir.resolve("handwritten.sv"), "// keep".getBytes(UTF_8))
    val filelist = dir.resolve("filelist.f")
    try {
      SvExporter.exportToDir(dir, new SvFastQueueDN())
      assert(read(filelist).linesIterator.toSeq == Seq("SvMux1H.sv", "SvOHToUInt.sv", "SvFastQueueDN.sv"))
      SvExporter.exportToDir(dir, new SvModule {
        setInline("legacy.v", "module legacy; endmodule\n")
      })
      assert(read(filelist) == "legacy.v\n")
      assert(read(dir.resolve("legacy.v")) == "module legacy; endmodule\n")
      val factory = () => new ClockGate
      SvRegistry.register(factory)
      SvRegistry.register(factory)
      SvRegistry.register(() => new SvBitSynchronizer())
      withModulePrefix("chip") { SvExporter.exportAllToDir(dir) }
      val previous = read(filelist)
      assert(previous.linesIterator.toSeq == Seq("chip_ClockGate.sv", "chip_SvBitSynchronizer.sv"))
      assert(!Files.exists(dir.resolve("SvFastQueueDN.sv")))
      assert(!Files.exists(dir.resolve("legacy.v")))
      assert(read(keep) == "// keep")
      SvRegistry.register(() => new SvModule {
        override def desiredName = "ClockGate"
        SvInline("// alternate ClockGate")
      })
      withModulePrefix("chip") { SvExporter.exportAllToDir(dir) }
      val renamed = read(filelist)
      assert(renamed.linesIterator.toSeq == Seq("chip_ClockGate.sv", "chip_SvBitSynchronizer.sv", "chip_ClockGate_1.sv"))
      assert(read(dir.resolve("chip_ClockGate_1.sv")).contains("module chip_ClockGate_1;"))
      SvRegistry.register(() => new SvModule {
        setInline("chip_ClockGate.sv", "module chip_ClockGate; // conflicting raw inline\nendmodule\n")
      })
      intercept[IllegalArgumentException] {
        withModulePrefix("chip") { SvExporter.exportAllToDir(dir) }
      }
      assert(read(filelist) == renamed)
      val explicit = SvExporter.exportAllToDir(dir, Seq(factory, factory))
      assert(explicit.map(_.moduleName) == Seq("ClockGate"))
      assert(read(filelist) == "ClockGate.sv\n")
    } finally {
      SvRegistry.clear()
      val files = Files.newDirectoryStream(dir)
      try files.forEach(p => Files.delete(p)) finally files.close()
      Files.delete(dir)
    }
  }
}
