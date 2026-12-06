// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files
import org.scalatest.funsuite.AnyFunSuite
import scala.sys.process.Process

class DsvRenderSpec extends AnyFunSuite {
  private def check(gen: => SvModule, fragments: String*): Unit = {
    val source = SvExporter.emit(gen).last.text
    fragments.foreach(s => assert(source.contains(s), s"Missing: $s\n$source"))
  }

  test("unsized decimal literals render distinctly from fill literals") {
    assert(SvRenderer.expr(0.svb) == "0")
    assert(SvRenderer.expr(1.svb) == "1")
    assert(SvRenderer.expr(42.svb) == "42")
    assert(SvRenderer.expr(BigInt("4294967296").svb) == "4294967296")
    assert(SvRenderer.expr(SvFill0) == "'0")
    assert(SvRenderer.expr(SvFill1) == "'1")
    assert(SvRenderer.expr(SvDontCare) == "'x")
    assert(SvFill0 ne SvFill0)
    assert(SvFill1 ne SvFill1)
    assert(SvDontCare ne SvDontCare)
    assert(SvRenderer.expr(SvDontCare(1)) == "1'bx")
    assert(SvRenderer.expr(SvDontCare(4)) == "4'bx")
    assert(SvDontCare(4) ne SvDontCare(4))
  }

  test("the queue definitions render parameters, instance wiring and sequential assignments") {
    check(new SvFastQueueD1(), "parameter integer DATA_WIDTH = 32", "parameter bit     PIPE       = 1'b1",
      "input  wire                    io_enq_valid,", "input  wire [DATA_WIDTH - 1:0] io_enq_bits,",
      "if (PIPE) begin : pipe_enabled", "wire                    enq_fire = io_enq_valid && enq_en;",
      "assign io_waterline = waterline;", "always_ff @(posedge clock or posedge reset)", "waterline <= 2'b01;",
      "u_count (", ".io_out(io_count)", "{DATA_WIDTH{1'b0}}", "\n\n  always_ff @(posedge clock or posedge reset)")
    check(new SvFastQueueDN(), "localparam integer MEM_DEPTH = DEPTH - 2;", "logic [DATA_WIDTH - 1:0] mem          [MEM_DEPTH];",
      "for (genvar i = 0; i < MEM_DEPTH; i = i + 1) begin : gen_mem_pack", "mem_read_inputs[i * DATA_WIDTH +: DATA_WIDTH]",
      "for (integer i = 0; i < MEM_DEPTH; i = i + 1) begin", ".INPUT_SIZE(DEPTH + 1)", "mem[i] <= enqd;")
  }

  test("the one-hot encoder, synchronizer and clock gate render generate constructs and clock edges") {
    check(new SvOHToUInt(), "localparam integer INDEX_WIDTH = (INPUT_SIZE > 1) ? $clog2(INPUT_SIZE) : 1;",
      "for (genvar b = 0; b < INDEX_WIDTH; b = b + 1)", "for (genvar i = 0; i < INPUT_SIZE; i = i + 1)",
      "(((i >> b) & 1) != 0) ? io_in[i] : 1'b0", "assign io_out[b] = |selected[b];")
    check(new SvBitSynchronizer(), "(* ASYNC_REG = \"TRUE\" *)", "always_ff @(posedge clock or negedge reset)",
      "sync_reg <= {STAGE{RESET_VALUE}};")
    check(new ClockGate, "input  wire TE,", "output wire Q", "`ifdef SYNTHESIS", "`elsif BYPASS_CLOCKGATE", "`else",
      "  logic EN;\n\n  always_latch begin", "EN = TE | E;", "  end\n\n  assign Q = CK & EN;", "`endif")
  }

  test("the syntax showcase renders literals, casts, packed arrays, debug statements and symbolic child arguments") {
    check(new SvSyntaxShowcase(), "logic [LANES - 1:0][WIDTH - 1:0] packed_buf;", "localparam logic [WIDTH - 1:0] ALL_ONES = '1;",
      "lit_bin = 2'b00;", "lit_hex = 8'hff;", "lit_oct = 6'o72;", "lit_dec = 6'd42;", "lit_dec8 = 8'd42;",
      "lit_unk = 4'b1x0z;", "lit_zero = 7'b0;", "zext_a = (WIDTH + 4)'(io_a);", "sext_b = (WIDTH + 4)'($signed(io_b));",
      "parity = (^io_a) ^ (&io_b);", "assign io_out = comb_out;", "always_comb begin", ".INPUT_SIZE(i)",
      "`ifndef PRINTF_COND_", "`ifndef STOP_COND_",
      "`ifndef SYNTHESIS", "initial begin", "packed_buf = '0;", "always_ff @(negedge clock or posedge reset)",
      "if (!(io_a == ALL_ONES || !signed_lt)) begin",
      "$fwrite(32'h80000002, \"Assertion failed at %0t in %m: unexpected condition\\n\", $time);",
      "if (`STOP_COND_) begin", "$fatal;",
      "$display(\"a=%h b=%h\", io_a, io_b);",
      "$fatal(1, \"illegal input combination\");", "// custom inline sv comment or pragma")
  }

  test("loop direction and SV operator grouping preserve the Scala expression tree") {
    class Loops extends SvModule {
      val clock = SvIO(Input(SvClock()))
      val a = SvBits(4)
      val b = SvBits(4)
      val c = SvBits(4)
      val alias = a
      val mixed = (alias & b) === c
      val shifted = a >> (b + c)
      val nested = a - (b - c)
      val combined = (a(0) && b(0)) || (c(0) && !a(1))
      val nestedMux = SvMux(a(0), SvMux(b(0), c, 0.svb), a)
      val WIDTH = SvParam(4, 4)
      val folded = SvBits(WIDTH - 1)
      val atomCast = SvZext(a, WIDTH)
      SvFor(0, 8) { _ => SvFor(8, 0, _ / 2, "descending") { _ => () } }
      SvFor(3, -1, _ + -1) { _ => () }
      SvFor(8, 0, _ >> 1) { _ => () }
      SvFor(1, 8, _ * 2) { _ => () }
      SvFor(0, SvMux(WIDTH > 1, SvLog2Ceil(WIDTH), svInt(1))) { _ => () }
      SvAlwaysFF(clock) { SvPrintf("a=%h", a) }
    }
    check(new Loops, "wire               mixed = (a & b) == c;", "wire [        3:0] shifted = a >> (b + c);",
      "wire [        3:0] nested = a - (b - c);", "wire               combined = (a[0] && b[0]) || (c[0] && !a[1]);",
      "wire [        3:0] nestedMux = a[0] ? (b[0] ? c : 0) : a;",
      "wire [WIDTH - 2:0] folded;", "wire [WIDTH - 1:0] atomCast = WIDTH'(a);",
      "for (genvar i = 0; i < 8; i = i + 1) begin : gen_for_0",
      "for (genvar j = 8; j > 0; j = j / 2)", "i > -1; i = i - 1", "i > 0; i = i >> 1", "i < 8; i = i * 2",
      "i < ((WIDTH > 1) ? $clog2(WIDTH) : 1); i = i + 1", "$write(\"a=%h\", a);")
    assert(!SvExporter.emit(new Loops).last.text.contains("alias"))
  }

  test("case renders exact matches, prefixes, multiple conditions and default branches") {
    class Decoder extends SvModule {
      val sel = SvIO(Input(SvBits(2)))
      val out = SvWire(SvBits(2))
      SvAlwaysComb {
        SvCase(sel) {
          SvIs("b00".svb, "b01".svb) { out := 0.svb(2) }
          SvDefault {
            SvCase(sel, SvCase.unique) {
              SvIs("b1z".svb) { out := 1.svb(2) }
              SvDefault {
                SvCase(sel, SvCase.priority) {
                  SvIs(2.svb(2)) { out := 2.svb(2) }
                  SvDefault { out := 3.svb(2) }
                }
              }
            }
          }
        }
      }
    }
    val source = SvExporter.emit(new Decoder).last.text
    assert(source.contains("\n    case (sel)\n      2'b00, 2'b01: begin"))
    assert(source.contains("unique case (sel)"))
    assert(source.contains("2'b1z: begin"))
    assert(source.contains("priority case (sel)"))
    assert("default: begin".r.findAllIn(source).size == 3)
    assert("endcase".r.findAllIn(source).size == 3)
    assert(!source.contains("casez"))
  }

  test("SvDontCare renders unsized and sized x literals in case, mux, and concat as clean SV-2012") {
    class DontCareDemo(width: SvIntArg = 8) extends SvModule {
      val WIDTH = SvParam(width, 8)
      val io = SvIO(new SvBundle {
        val sel = Input(SvBits(2))
        val in = Input(SvBits(WIDTH))
        val caseOut = Output(SvBits(WIDTH))
        val muxSized = Output(SvBits(WIDTH))
        val muxUnsized = Output(SvBits(WIDTH))
        val catConst = Output(SvBits(WIDTH + 4))
        val catParam = Output(SvBits(WIDTH + WIDTH))
        val wideOut = Output(SvBits(WIDTH + 1))
      })

      val UNDEF = SvLocalParam(SvBits(WIDTH), SvDontCare)
      val dc1 = SvDontCare(1)
      val dc4 = SvDontCare(4)
      val dcParam = SvDontCare(WIDTH)
      val dcExpr = SvDontCare(WIDTH + 1)

      val comb = SvWire(SvBits(WIDTH))
      SvAlwaysComb {
        SvCase(io.sel) {
          SvIs("b00".svb) { comb := io.in }
          SvIs("b01".svb) { comb := UNDEF }
          SvDefault { comb := SvDontCare }
        }
      }

      io.caseOut := comb
      io.muxSized := SvMux(io.sel(0), io.in, SvDontCare(WIDTH))
      io.muxUnsized := SvMux(io.sel(1), io.in, SvDontCare)
      io.catConst := SvCat(io.in, SvDontCare(4))
      io.catParam := SvCat(io.in, SvDontCare(WIDTH))
      io.wideOut := SvMux(dc1, dcExpr, SvCat(dcParam, dc4(0)))
    }

    val source = SvExporter.emit(new DontCareDemo()).last
    assert(source.text.contains("localparam logic [WIDTH - 1:0] UNDEF = 'x;"), source.text)
    assert(source.text.contains("= 1'bx;"), source.text)
    assert(source.text.contains("= 4'bx;"), source.text)
    assert(source.text.contains("= {WIDTH{1'bx}};"), source.text)
    assert(source.text.contains("= {(WIDTH + 1) {1'bx}};"), source.text)
    assert(source.text.contains("default: begin\n        comb = 'x;\n      end"), source.text)
    assert(source.text.contains("io_sel[0] ? io_in : {WIDTH{1'bx}};"), source.text)
    assert(source.text.contains("io_sel[1] ? io_in : 'x;"), source.text)
    assert(source.text.contains("{io_in, 4'bx};"), source.text)
    assert(source.text.contains("{io_in, {WIDTH{1'bx}}};"), source.text)

    val file = Files.createTempFile("dsv-dontcare", ".sv")
    try {
      Files.write(file, source.text.getBytes(UTF_8))
      val lintOut = new StringBuilder
      val lintLogger = scala.sys.process.ProcessLogger(s => lintOut.append(s).append('\n'), s => lintOut.append(s).append('\n'))
      assert(Process(Seq("iverilog", "-g2012", "-Wall", "-tnull", "-s", source.moduleName, file.toString)).!(lintLogger) == 0)
      assert(lintOut.toString.trim.isEmpty, s"Unexpected lint output:\n$lintOut")
    } finally Files.delete(file)
  }

  test("optional bundle fields only render present DSV ports") {
    val source = SvExporter.emit(new SvOptionalPorts).last.text
    assert("(?m)^  (input|output) +wire".r.findAllIn(source).size == 4)
    assert(source.contains("assign grouped_out = grouped_in;"))
    assert(source.contains("assign out         = in;"))
    Seq("missing", "metadata", "absent", "emptyGrouped", "emptyFlat").foreach { name =>
      assert(!source.contains(name))
    }
  }

  test("SvDecoupled accepts SvBundle payloads and propagates Flipped directions") {
    class Payload(hasTag: Boolean) extends SvBundle {
      val addr = SvBits(8)
      val flag = SvBool()
      val tag = if (hasTag) Some(SvBits(4)) else None
    }
    class Pipe extends SvModule {
      val in = SvIO(Flipped(SvDecoupled(new Payload(false))))
      val out = SvIO(SvDecoupled(new Payload(true)))
      out.valid := in.valid
      out.bits.addr := in.bits.addr
      out.bits.flag := in.bits.flag
      out.bits.tag.get := 0.svb(4)
      in.ready := out.ready
    }
    check(
      new Pipe,
      "input  wire       in_valid,",
      "input  wire [7:0] in_bits_addr,",
      "input  wire       in_bits_flag,",
      "output wire       in_ready,",
      "output wire       out_valid,",
      "output wire [7:0] out_bits_addr,",
      "output wire       out_bits_flag,",
      "output wire [3:0] out_bits_tag,",
      "input  wire       out_ready"
    )
    assert(!SvExporter.emit(new Pipe).last.text.contains("in_bits_tag"))
  }

  test("standalone content deduplication resolves children before hashing parents") {
    class Top extends SvModule {
      val a0 = SvModule(new SvSpecializedCell(false))(_ => ())
      val a1 = SvModule(new SvSpecializedCell(false))(_ => ())
      val b0 = SvModule(new SvSpecializedCell(true))(_ => ())
      val b1 = SvModule(new SvSpecializedCell(true))(_ => ())
    }
    for (prefix <- Seq("", "soc")) {
      val sources = chisel3.withModulePrefix(prefix) { SvExporter.emit(new Top) }
      val stem = if (prefix.isEmpty) "" else s"${prefix}_"
      val leaf = s"${stem}SvSpecializedLeaf"
      val cell = s"${stem}SvSpecializedCell"
      assert(sources.map(_.moduleName) == Seq(leaf, cell, s"${leaf}_1", s"${cell}_1", s"${stem}Top"))
      assert(sources.map(_.fileName) == sources.map(src => s"${src.moduleName}.sv"))
      assert(sources(1).text.contains(s"$leaf leaf ("))
      assert(sources(3).text.contains(s"${leaf}_1 leaf ("))
      val top = sources.last.text
      for ((name, instance) <- Seq(cell -> "a0", cell -> "a1", s"${cell}_1" -> "b0", s"${cell}_1" -> "b1")) {
        assert(top.contains(s"$name $instance ("))
      }
    }
  }

  test("content deduplication skips names already used by other definitions") {
    class Reserved extends SvModule {
      override def desiredName = "SvSpecializedLeaf_1"
      SvInline("// reserved")
    }
    val sources = SvExporter.emit(new SvModule {
      SvModule(new Reserved)(_ => ())
      SvModule(new SvSpecializedLeaf(false))(_ => ())
      SvModule(new SvSpecializedLeaf(true))(_ => ())
    })
    assert(sources.init.map(_.moduleName) == Seq("SvSpecializedLeaf_1", "SvSpecializedLeaf", "SvSpecializedLeaf_2"))
  }

  test("casez renders prefixes, nested branches and blank lines as legal SV-2012 with both wildcard imports") {
    import chisel3.dsv._
    import chisel3.util._

    def fallback(body: => Unit): Unit = SvDefault(body)

    class Decoder extends SvModule {
      val sel = SvIO(Input(SvBits(4)))
      val low = SvIO(Input(SvBool()))
      val out = SvWire(SvBits(2))
      SvAlwaysComb {
        out := 0.svb(2)
        SvCaseZ(sel) {
          SvIs("b1???".svb) {
            SvCaseZ(low, SvCaseZ.unique) {
              SvIs(true.svb) { out := 3.svb(2) }
              fallback { out := 2.svb(2) }
            }
          }
          SvIs("b01??".svb, "b001?".svb) { out := 1.svb(2) }
          SvDefault {
            SvCaseZ(low, SvCaseZ.priority) {
              SvDefault { out := 0.svb(2) }
            }
          }
        }
      }
    }

    val source = SvExporter.emit(new Decoder).last
    val expected = """|  always_comb begin
                      |    out = 2'b0;
                      |
                      |    casez (sel)
                      |      4'b1???: begin
                      |        unique casez (low)
                      |          1'b1: begin
                      |            out = 2'd3;
                      |          end
                      |
                      |          default: begin
                      |            out = 2'd2;
                      |          end
                      |        endcase
                      |      end
                      |
                      |      4'b01??, 4'b001?: begin
                      |        out = 2'd1;
                      |      end
                      |
                      |      default: begin
                      |        priority casez (low)
                      |          default: begin
                      |            out = 2'b0;
                      |          end
                      |        endcase
                      |      end
                      |    endcase
                      |  end""".stripMargin.linesIterator.mkString("\n")
    assert(source.text.contains(expected), source.text)
    val file = Files.createTempFile("dsv-casez", ".sv")
    try {
      Files.write(file, source.text.getBytes(UTF_8))
      assert(Process(Seq("iverilog", "-g2012", "-tnull", "-s", source.moduleName, file.toString)).! == 0)
    } finally Files.delete(file)
  }

  test("SvOnehotChk renders a Chisel-style assertion with %0t and %m that Icarus lints cleanly and executes") {
    class OnehotCheck extends SvModule {
      val clock = SvIO(Input(SvClock()))
      val reset = SvIO(Input(SvBool()))
      val ptr = SvIO(Input(SvBits(4)))

      SvIfNDef("SYNTHESIS") {
        SvAlways(clock) {
          SvIf(!reset) { SvAssert(SvOnehotChk(ptr), "ptr must be one-hot (ptr=%h)", ptr) }
        }
      }
    }

    val source = SvExporter.emit(new OnehotCheck).last
    val expected = """|`ifndef SYNTHESIS
                      |  always @(posedge clock) begin
                      |    if (!reset) begin
                      |      if (!$onehot(ptr)) begin
                      |        if (`PRINTF_COND_) begin
                      |          $fwrite(32'h80000002, "Assertion failed at %0t in %m: ptr must be one-hot (ptr=%h)\n", $time, ptr);
                      |        end
                      |        if (`STOP_COND_) begin
                      |          $fatal;
                      |        end
                      |      end
                      |    end
                      |  end
                      |`endif""".stripMargin.linesIterator.mkString("\n")
    assert(source.text.contains("`ifndef PRINTF_COND_"), source.text)
    assert(!source.text.contains("ASSERT_VERBOSE_COND"), source.text)
    assert(source.text.contains("`ifndef STOP_COND_"), source.text)
    assert(source.text.contains(expected), source.text)
    val dir = Files.createTempDirectory("dsv-onehot")
    try {
      val dut = Files.write(dir.resolve("OnehotCheck.sv"), source.text.getBytes(UTF_8))
      val lintOut = new StringBuilder
      val lintLogger = scala.sys.process.ProcessLogger(s => lintOut.append(s).append('\n'), s => lintOut.append(s).append('\n'))
      assert(Process(Seq("iverilog", "-g2012", "-tnull", "-s", source.moduleName, dut.toString)).!(lintLogger) == 0)
      assert(lintOut.toString.trim.isEmpty, s"Unexpected lint output:\n$lintOut")
      val tb = Files.write(dir.resolve("tb.sv"),
        """module tb;
          |  reg clock = 0;
          |  reg reset = 0;
          |  reg [3:0] ptr = 4'b0000;
          |  OnehotCheck u_dut (.clock(clock), .reset(reset), .ptr(ptr));
          |  initial begin
          |    #5 clock = 1;
          |    #5 $finish;
          |  end
          |endmodule
          |""".stripMargin.getBytes(UTF_8))
      val sim = dir.resolve("sim.vvp")
      assert(Process(Seq("iverilog", "-g2012", "-o", sim.toString, dut.toString, tb.toString)).! == 0)
      val runOut = new StringBuilder
      val runLogger = scala.sys.process.ProcessLogger(s => runOut.append(s).append('\n'), s => runOut.append(s).append('\n'))
      Process(Seq("vvp", sim.toString)).!(runLogger)
      val output = runOut.toString
      assert(output.contains("Assertion failed at 5 in tb.u_dut: ptr must be one-hot (ptr=0)"), output)
    } finally {
      val files = Files.newDirectoryStream(dir)
      try files.forEach(p => Files.delete(p)) finally files.close()
      Files.delete(dir)
    }
  }

  test("bundled verible-verilog-format aligns declarations, assigns and wraps lines at 130 columns") {
    class Formatted extends SvModule {
      val WIDTH = SvParam(8, 8)
      val DEPTH = SvParam(4, 4)
      val io = SvIO(new SvBundle {
        val in = Input(SvBits(WIDTH))
        val out = Output(SvBits(WIDTH))
        val flag = Output(SvBool())
        val long_out = Output(SvBits(WIDTH))
      })
      val ADDR_W = SvLocalParam(SvLog2Ceil(DEPTH))
      val MASK = SvLocalParam(SvBits(WIDTH), SvFill1)

      val reg_a = SvReg(SvBool())
      val reg_wide = SvReg(SvBits(DEPTH * WIDTH))

      val w_short = SvBits(ADDR_W)
      val w_expr = SvZext(io.in, WIDTH + 1)
      val w_arr = SvMem(DEPTH, SvBits(WIDTH))

      io.out := reg_wide(WIDTH - 1, 0)
      io.flag := reg_a

      SvIf(DEPTH > 1, "gen_long") {
        io.long_out := reg_wide(WIDTH - 1, 0) ^ (MASK & io.in) ^ (MASK | io.in) ^ (MASK + io.in) ^ (MASK - io.in) ^ (MASK & ~io.in) ^ (MASK | ~io.in)
      }
    }

    val text = SvExporter.emit(new Formatted).last.text
    assert(text.contains("localparam integer               ADDR_W = $clog2(DEPTH);"), text)
    assert(text.contains("localparam logic   [WIDTH - 1:0] MASK   = '1;"), text)
    assert(text.contains("logic                       reg_a;"), text)
    assert(text.contains("logic [DEPTH * WIDTH - 1:0] reg_wide;"), text)
    assert(text.contains("wire [ADDR_W - 1:0] w_short;"), text)
    assert(text.contains("wire [     WIDTH:0] w_expr = (WIDTH + 1)'(io_in);"), text)
    assert(text.contains("assign io_out  = reg_wide[WIDTH - 1:0];"), text)
    assert(text.contains("assign io_flag = reg_a;"), text)
    assert(text.contains("\n        (MASK | ~io_in);"), text)
    assert(text.linesIterator.forall(_.length <= 130), s"Line exceeded 130 columns:\n$text")
  }

  test("Icarus lints all six example modules and their dependencies as SV-2012") {
    val dir = Files.createTempDirectory("dsv-lint")
    val roots = Seq[() => SvModule](() => new SvFastQueueD1(), () => new SvFastQueueDN(), () => new SvOHToUInt(),
      () => new SvBitSynchronizer(), () => new ClockGate, () => new SvSyntaxShowcase())
    try roots.foreach { factory =>
      val sources = SvExporter.emit(factory())
      val files = sources.map(s => Files.write(dir.resolve(s.fileName), s.text.getBytes(UTF_8)).toString)
      assert(Process(Seq("iverilog", "-g2012", "-tnull", "-s", sources.last.moduleName) ++ files).! == 0)
    }
    finally {
      val files = Files.newDirectoryStream(dir)
      try files.forEach(p => Files.delete(p)) finally files.close()
      Files.delete(dir)
    }
  }
}
