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
