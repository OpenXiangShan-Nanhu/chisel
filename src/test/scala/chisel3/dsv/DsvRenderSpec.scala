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

  test("curried defaults use previous SV parameters and ordinary Scala arguments in order") {
    val initial = 4
    class Memory(offset: Int, protected val DEPTH: SvIntParam = initial)(
      protected val ADDR_WIDTH: SvIntParam = SvMux(DEPTH === 1, svInt(1), SvLog2Ceil(DEPTH)),
      ENABLE: SvBoolParam = DEPTH > offset
    )(val SIZE: SvIntParam = SvMux(ENABLE, ADDR_WIDTH + offset, DEPTH)) extends SvModule {
      require(DEPTH.getVal == 16 && ADDR_WIDTH.getVal == 4 && ENABLE.getVal && SIZE.getVal == 6)
      val address = SvIO(Input(SvBits(ADDR_WIDTH)))
    }
    val text = rawText(new Memory(2, 16)()()).filterNot(_.isWhitespace)
    val params = "parameterintegerDEPTH=4,parameterintegerADDR_WIDTH=(DEPTH==1)?1:$clog2(DEPTH)," +
      "parameterbitENABLE=DEPTH>2,parameterintegerSIZE=ENABLE?ADDR_WIDTH+2:DEPTH"
    assert(text.contains(params), text)
    assert(text.contains("inputwire[ADDR_WIDTH-1:0]address"), text)
  }

  test("expression arguments forward through multiple parents with one registration per parameter") {
    class Base(protected val WIDTH: SvIntParam = 8, protected val ENABLE: SvBoolParam = true) extends SvModule {
      val data = SvBits(WIDTH)
      SvIf(ENABLE) { data := SvFill0 }
    }
    class Middle(w: SvIntExpr, e: SvBoolExpr) extends Base(w, e)
    class Child(w: SvIntExpr, e: SvBoolExpr) extends Middle(w, e) {
      require(WIDTH.getVal == 6 && !ENABLE.getVal)
    }
    class Parent(WIDTH: SvIntParam = 5, ENABLE: SvBoolParam = true) extends SvModule {
      val child = SvModule(new Child(WIDTH + 1, !ENABLE))(_ => ())
    }
    val sources = SvExporter.emit(new Parent())
    val child = sources.head.text.filterNot(_.isWhitespace)
    assert(child.contains("moduleChild#(parameterintegerWIDTH=8,parameterbitENABLE=1'b1);"), child)
    assert(child.contains("wire[WIDTH-1:0]data;") && child.contains("if(ENABLE)"), child)
    val parent = sources.last.text.filterNot(_.isWhitespace)
    assert(parent.contains("Child#(.WIDTH(WIDTH+1),.ENABLE(!ENABLE))"), parent)
  }

  test("the super constructor receives the raw argument before the child registers it") {
    class Parent(width: SvIntExpr) extends SvModule {
      require(width.constant.contains(BigInt(6)))
    }
    class Child(WIDTH: SvIntParam = 4) extends Parent(WIDTH) {
      val data = SvBits(WIDTH)
    }
    check(new Child(6), "parameter integer WIDTH = 4", "wire [WIDTH - 1:0] data;")
  }

  test("explicit SvParam remains available for conditional parameters") {
    class Optional(include: Boolean, width: SvIntExpr, enabled: SvBoolExpr) extends SvModule {
      if (include) {
        val W: SvIntParam = SvParam(width, 8)
        val E: SvBoolParam = SvParam(enabled, false)
        require(W.getVal == 3 && E.getVal)
        SvIf(E) { val bits = SvBits(W) }
      }
      SvInline("// end")
    }
    val text = rawText(new Optional(true, 3, true))
    assert(text.contains("parameter integer W = 8") && text.contains("parameter bit E = 1'b0"), text)
    assert(!rawText(new Optional(false, 3, true)).contains("parameter"))
  }

  test("SvBitsParam literals and conversions work outside an SvModule") {
    val unsized: SvBitsParam = BigInt(42)
    assert(unsized.getBigInt == 42)
    intercept[IllegalArgumentException](unsized.getWidthExpr)
    assert(SvRenderer.expr(SvBitsParam(1, 0)) == "1'b0")
    assert(SvRenderer.expr(SvBitsParam(1, 1)) == "1'b1")
    assert(SvRenderer.expr(SvBitsParam(16, 0)) == "16'h0")
    assert(SvBitsParam(16, SvFill0).getBigInt == 0)
    assert(SvBitsParam(16, SvFill1).getBigInt == 65535)
    assert(SvBitsParam(8, SvBitsParam(8, 25)).getBigInt == 25)
    assert(SvBitsParam(16, SvBitsParam(8, SvFill1)).getBigInt == 255)
    for ((expr, n) <- Seq("b1010".svb -> 10, "o72".svb -> 58, "hF_f".svb -> 255, "d42".svb -> 42, 37.svb(8) -> 37)) {
      val arg: SvBitsParam = expr
      assert(arg.getBigInt == n && arg.getWidthExpr == expr.widthExpr.get)
      assert(SvBitsParam(16, expr).getBigInt == n)
    }
    for (expr <- Seq(SvDontCare, SvDontCare(8), "hx".svb, "b1z".svb, "b1?".svb)) {
      val arg = SvBitsParam(8, expr)
      assert(arg.getBigIntOpt.isEmpty)
      intercept[IllegalArgumentException](arg.getBigInt)
    }
  }

  test("SvBitsParam.concat keeps 16 MSB-first literals in defaults and overrides while BigInt stays packed") {
    val masks = Seq.tabulate(16)(i => (BigInt(1) << (255 - i)) | i)
    val bitmap = masks.reverse.zipWithIndex.map { case (mask, i) => mask << (256 * i) }.sum
    val table = SvBitsParam.concat(256, masks)
    assert(table.getWidthExpr.value.contains(BigInt(4096)))
    assert(table.getBigInt == bitmap)
    assert(SvExpr.isConstant(table))
    val hex = s"4096'h${bitmap.toString(16)}"
    assert(SvRenderer.expr(SvBitsParam(4096, bitmap)) == hex)

    class Router(RC_TAB: SvBitsParam = SvBitsParam.concat(256, masks)) extends SvModule
    class Parent extends SvModule {
      val parts = SvModule(new Router(SvBitsParam.concat(256, masks.reverse)))(_ => ())
      val direct = SvModule(new Router(bitmap))(_ => ())
    }
    def cat(values: Seq[BigInt]) = values.map(v => s"256'h${v.toString(16)}").mkString("{", ",", "}")
    val sources = SvExporter.emit(new Parent)
    val child = sources.head.text.filterNot(_.isWhitespace)
    val parent = sources.last.text.filterNot(_.isWhitespace)
    assert(child.contains(s"parameterlogic[4095:0]RC_TAB=${cat(masks)}"), child)
    assert(parent.contains(s".RC_TAB(${cat(masks.reverse)}))parts("), parent)
    assert(parent.contains(s".RC_TAB($hex))direct("), parent)
  }

  test("SvBitsParam.concat renders single bits in binary and evaluates them MSB first") {
    val bits = SvBitsParam.concat(1, Seq(1, 0, 1, 1))
    assert(SvRenderer.expr(bits) == "{1'b1, 1'b0, 1'b1, 1'b1}")
    assert(bits.getBigInt == 11)
    assert(bits.getWidthExpr.value.contains(BigInt(4)))
  }

  test("SvBitsParam.concat requires a positive width and nonempty, unsigned, fitting elements") {
    for (width <- Seq(0, -1)) intercept[IllegalArgumentException](SvBitsParam.concat(width, Seq(0)))
    val empty = intercept[IllegalArgumentException](SvBitsParam.concat(8, Iterable.empty))
    assert(empty.getMessage.contains("SvBitsParam.concat requires at least one element"))
    intercept[IllegalArgumentException](SvBitsParam.concat(8, Seq(0, -1)))
    intercept[IllegalArgumentException](SvBitsParam.concat(8, Seq(0, 256)))
  }

  test("packed defaults retain curried widths, fills, sized literals and wide numeric casts through Verible") {
    val bitmap = (BigInt(1) << 511) | 0x1234
    class Defaults(N: SvIntParam = 4, M: SvIntParam = 128)(
      ZERO: SvBitsParam = SvBitsParam(N * M, SvFill0),
      ONES: SvBitsParam = SvBitsParam(N * M, SvFill1),
      UNKNOWN: SvBitsParam = SvBitsParam(N * M, SvDontCare),
      SIZED_X: SvBitsParam = SvDontCare(N * M),
      BYTE_X: SvBitsParam = SvDontCare(8),
      HEX: SvBitsParam = "hff".svb,
      DEC: SvBitsParam = 0.svb(16),
      MASK: SvBitsParam = SvBitsParam(N * M, bitmap)
    ) extends SvModule {
      require(ZERO.getBigInt == 0 && ONES.getBigInt == (BigInt(1) << 512) - 1)
      require(UNKNOWN.getBigIntOpt.isEmpty && SIZED_X.getBigIntOpt.isEmpty && BYTE_X.getBigIntOpt.isEmpty)
      require(HEX.getBigInt == 255 && DEC.getBigInt == 0 && MASK.getBigInt == bitmap)
      val out = SvIO(Output(SvBits(MASK.getWidthExpr)))
      out := MASK
    }
    val formatted = SvExporter.emit(new Defaults()()).head.text
    assert(formatted.contains("[N * M - 1:0]"), formatted)
    val text = formatted.filterNot(_.isWhitespace)
    val decl = "parameterlogic[N*M-1:0]"
    for (fragment <- Seq(decl + "ZERO='0", decl + "ONES='1", decl + "UNKNOWN='x",
      decl + "SIZED_X={(N*M){1'bx}}", "parameterlogic[7:0]BYTE_X=8'bx", "parameterlogic[7:0]HEX=8'hff",
      "parameterlogic[15:0]DEC=16'b0", decl + s"MASK=(N*M)'(512'h${bitmap.toString(16)})",
      "outputwire[N*M-1:0]out", "assignout=MASK;")) assert(text.contains(fragment), formatted)
  }

  test("packed instance arguments expand child widths in the parent and preserve expression overrides") {
    val bitmap = (BigInt(1) << 511) | 1
    class RouterRc(N: SvIntParam = 4, M: SvIntParam = 128)(
      val RC_TAB: SvBitsParam = SvBitsParam(N * M, SvFill0)
    ) extends SvModule {
      val out = SvIO(Output(SvBool()))
      out := RC_TAB(0)
    }
    class Parent(PN: SvIntParam = 4, PM: SvIntParam = 128)(
      PARENT_TAB: SvBitsParam = SvBitsParam(PN * PM, SvFill1)
    ) extends SvModule {
      val concrete = SvModule(new RouterRc(4, 128)(bitmap))(_ => ())
      val symbolic = SvModule(new RouterRc(PN, PM)(BigInt("deadbeef", 16)))(_ => ())
      val wide = SvModule(new RouterRc(PN, PM)(bitmap))(_ => ())
      val zero = SvModule(new RouterRc(PN, PM)(0))(_ => ())
      val fill = SvModule(new RouterRc(4, 128)(SvFill0))(_ => ())
      val ones = SvModule(new RouterRc(4, 128)(SvFill1))(_ => ())
      val unknown = SvModule(new RouterRc(4, 128)(SvDontCare))(_ => ())
      val hex = SvModule(new RouterRc(1, 8)("hff".svb))(_ => ())
      val decimal = SvModule(new RouterRc(1, 16)(0.svb(16)))(_ => ())
      val forwarded = SvModule(new RouterRc(PN, PM)(PARENT_TAB)) { m =>
        require(m.RC_TAB.getBigInt == PARENT_TAB.getBigInt)
      }
      val slice = SvModule(new RouterRc(1, PM)(PARENT_TAB.range(PM, PM)))(_ => ())
      val cat = SvModule(new RouterRc(1, 8)(SvCat("ha".svb, "h5".svb)))(_ => ())
    }
    val sources = SvExporter.emit(new Parent()())
    assert(sources.map(_.moduleName) == Seq("RouterRc", "Parent"))
    val text = sources.last.text.filterNot(_.isWhitespace)
    for ((name, value) <- Seq(
      "concrete" -> s"512'h${bitmap.toString(16)}", "symbolic" -> "(PN*PM)'(32'hdeadbeef)",
      "wide" -> s"(PN*PM)'(512'h${bitmap.toString(16)})", "zero" -> "'0", "fill" -> "'0", "ones" -> "'1",
      "unknown" -> "'x", "hex" -> "8'hff", "decimal" -> "16'b0", "forwarded" -> "PARENT_TAB",
      "slice" -> "PARENT_TAB[PM+:PM]", "cat" -> "{4'ha,4'h5}"
    )) assert(text.contains(s".RC_TAB($value))$name("), text)
  }

  test("a genvar-dependent width stays symbolic for packed fills and numeric casts") {
    class Sized(W: SvIntParam = 8)(val P: SvBitsParam = SvBitsParam(W + 1, SvFill0)) extends SvModule
    val source = SvExporter.emit(new SvModule {
      SvFor(1, 4) { i =>
        SvModule(new Sized(i)(SvFill1)) { child =>
          require(child.P.getBigIntOpt.isEmpty)
        }
        SvModule(new Sized(i)(3)) { child =>
          require(child.P.getBigInt == 3)
        }
      }
    }).last.text.filterNot(_.isWhitespace)
    assert(source.contains(".W(i),.P('1)"), source)
    assert(source.contains(".W(i),.P((i+1)'(2'h3))"), source)
  }

  test("explicit packed SvParam sizes numeric arguments and defaults without changing fill literals") {
    val bitmap = (BigInt(1) << 100) + 1
    class Explicit extends SvModule {
      val A = SvParam(8, SvFill1, SvFill0)
      val B = SvParam(8, SvDontCare, SvFill1)
      val C = SvParam(8, SvFill0, SvDontCare)
      val D = SvParam(128, bitmap, bitmap)
      val E = SvParam(1, 1, 0)
      require(A.getBigInt == 255 && B.getBigIntOpt.isEmpty && C.getBigInt == 0)
      require(D.getBigInt == bitmap && E.getBigInt == 1)
    }
    val sources = SvExporter.emit(new SvModule {
      val u = SvModule(new Explicit)(_ => ())
    })
    val child = sources.head.text.filterNot(_.isWhitespace)
    val parent = sources.last.text.filterNot(_.isWhitespace)
    val hex = s"128'h${bitmap.toString(16)}"
    for (decl <- Seq("[7:0]A='0", "[7:0]B='1", "[7:0]C='x", s"[127:0]D=$hex", "[0:0]E=1'b0"))
      assert(child.contains("parameterlogic" + decl), child)
    assert(parent.contains(s".A('1),.B('x),.C('0),.D($hex),.E(1'b1)"), parent)
  }

  test("packed parameters reject missing widths, nonpositive widths and invalid numeric arguments") {
    class NoWidth(P: SvBitsParam = SvFill0) extends SvModule
    class Bare(P: SvBitsParam = BigInt(5)) extends SvModule
    for (gen <- Seq(() => new NoWidth(), () => new Bare())) {
      val error = intercept[IllegalArgumentException](SvExporter.emit(gen()))
      assert(error.getMessage.contains("SvBitsParam default requires a known width"), error.getMessage)
    }
    intercept[IllegalArgumentException](SvBitsParam(0, 0))
    intercept[IllegalArgumentException](SvBitsParam(-1, SvFill1))
    intercept[IllegalArgumentException](SvBitsParam(8, BigInt(-1)))
    intercept[IllegalArgumentException](SvBitsParam(8, BigInt(256)))
    class Checked(W: SvIntParam = 8)(P: SvBitsParam = SvBitsParam(W, SvFill0)) extends SvModule
    intercept[IllegalArgumentException](SvExporter.emit(new Checked(0)(SvFill1)))
    intercept[IllegalArgumentException](SvExporter.emit(new Checked(8)(BigInt(-1))))
    intercept[IllegalArgumentException](SvExporter.emit(new Checked(512)(BigInt(1) << 512)))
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
      "  logic EN;\n  always_latch begin", "EN = TE | E;", "  end\n  assign Q = CK & EN;", "`endif")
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
    class Loops(WIDTH: SvIntParam = 4) extends SvModule {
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

  test("compiler-inserted blank lines follow the Scala DSV source layout") {
    class Layout extends SvModule {
      val first = SvBits(1)

      val second = SvBits(1)
      val third = SvBits(1)
    }

    val source = SvExporter.emit(new Layout).last.text
    val lines = source.linesIterator.toSeq
    val first = lines.indexWhere(_.contains("wire [0:0] first;"))
    val second = lines.indexWhere(_.contains("wire [0:0] second;"))
    assert(first >= 0 && second == first + 2, source)
    assert(lines(first + 1).trim.isEmpty, source)
    assert(lines(second + 1).contains("wire [0:0] third;"), source)
  }

  test("SvNewLine preserves a single blank line only between statements") {
    class Layout extends SvModule {
      SvNewLine()
      SvInitial {
        SvNewLine()
        SvDisplay("first")
        SvNewLine()
        SvNewLine()
        SvDisplay("second")
        SvNewLine()
      }
      SvNewLine()
    }

    assert(rawText(new Layout) ==
      """|module Layout;
         |  initial begin
         |    $display("first");
         |
         |    $display("second");
         |  end
         |endmodule
         |""".stripMargin)
  }

  test("IO and bundle layout does not add module-level blank lines") {
    class IoLayout extends SvModule {
      val io = SvIO(new SvBundle {
        val first = Input(SvBits(1))

        val second = Input(SvBits(1))
      })
      val body = SvBits(1)
    }

    val lines = SvExporter.emit(new IoLayout).last.text.linesIterator.toSeq
    val first = lines.indexWhere(_.contains("input wire [0:0] io_first,"))
    val second = lines.indexWhere(_.contains("input wire [0:0] io_second"))
    assert(first >= 0 && second == first + 1, lines.mkString("\n"))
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
    class DontCareDemo(WIDTH: SvIntParam = 8) extends SvModule {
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

  private class Entry(width: SvIntExpr = 8) extends SvBundle {
    val data = SvBits(width)
    val sub = new SvBundle {
      val flag = Option.when(true)(SvBool())
      val absent = Option.when(false)(SvBits(9))
    }
  }

  test("local bundle prefixes override field seeds while grouped and flat ports keep their names") {
    val source = SvExporter.emit(new SvModule {
      val clock = SvIO(Input(SvClock()))
      val in = SvIO(Input(new Entry))
      val out = SvFlatIO(Output(new Entry))
      val req_flit = new Entry
      val req_comb = SvWire(new Entry)
      val req_q = SvReg(new Entry)
      val other = (new Entry).suggestName("explicit")
      req_flit.forceAutoSeed("x$12")
      req_comb.suggestName("next_req")
      req_flit.data := in.data
      req_flit.sub.flag.get := in.sub.flag.get
      SvAlwaysComb {
        req_comb.data := req_flit.data
        req_comb.sub.flag.get := req_flit.sub.flag.get
      }
      SvAlwaysFF(clock) {
        req_q.data := req_comb.data
        req_q.sub.flag.get := req_comb.sub.flag.get
      }
      out.data := req_q.data
      out.sub.flag.get := req_q.sub.flag.get
    }).last.text.replaceAll("\\s+", " ")
    for ((kind, prefix) <- Seq("wire" -> "req_flit", "wire" -> "explicit", "logic" -> "next_req", "logic" -> "req_q")) {
      assert(source.contains(s"$kind [7:0] ${prefix}_data;"), source)
      assert(source.contains(s"$kind ${prefix}_sub_flag;"), source)
    }
    assert(source.contains("assign req_flit_data = in_data;"), source)
    assert(source.contains("next_req_sub_flag = req_flit_sub_flag;"), source)
    assert(source.contains("req_q_data <= next_req_data;"), source)
    assert(source.contains("assign sub_flag = req_q_sub_flag;"), source)
    assert(!source.contains("absent") && !source.contains("x$12"), source)
  }

  test("bundle arrays preserve payload order, symbolic dimensions, kinds and typed indexed views") {
    class BundleArrays(DEPTH: SvIntParam = 5, W: SvIntParam = 8) extends SvModule {
      val clock = SvIO(Input(SvClock()))
      val sel = SvIO(Input(SvBits(3)))
      val mem: SvBundleMem[Entry] = SvMem(5, new Entry)
      val vec: SvBundleVec[Entry] = SvVec(5, new Entry)
      val wide = SvMem(DEPTH, new Entry(W)).suggestName("responses")
      val packedEntries = SvVec(DEPTH, new Entry(W))
      val entries_q = SvReg(SvMem(DEPTH, new Entry(W)))
      val comb = SvWire(SvVec(DEPTH, new Entry(W)))
      val vec_q = SvReg(SvVec(5, new Entry))
      val staging = SvWire(SvMem(5, new Entry))
      val word = SvBits(9)
      val view: Entry = mem(0)
      val bits: SvBits = view.data
      val flag: SvBool = view.sub.flag.get
      assert(mem.length.constant.contains(BigInt(5)))
      assert((comb.length eq DEPTH) && (entries_q.length eq DEPTH))
      assert(SvRenderer.expr(wide(sel).getWidth) == "W + 1")
      assert(SvRenderer.expr(packedEntries(sel).data.widthExpr.get) == "W")
      mem.forceAutoSeed("x$7")
      word := view.asSvBits
      vec(1).asSvBits := word
      vec(2).data := SvCat(bits(5, 4), mem(sel).data.range(0, 5), flag)
      vec(2).sub.flag.get := mem(sel).data(7)
      SvAlwaysFF(clock) {
        entries_q(sel).sub.flag.get := true.svb
        entries_q(sel).data := comb(sel).data
        vec_q(0).data := vec(1).data
      }
      SvAlwaysComb {
        SvFor(0, DEPTH) { i =>
          comb(i).data := wide(i).data
          staging(i).sub.flag.get := packedEntries(i).sub.flag.get
        }
      }
      SvMem(2, new Entry).apply(0).data := SvFill0
      SvVec(2, new Entry).apply(1).data := SvFill1
    }
    val source = SvExporter.emit(new BundleArrays()).last.text
    val compact = source.replaceAll("\\s+", "")
    for (fragment <- Seq(
      "wire[7:0]mem_data[5];wiremem_sub_flag[5];", "wire[4:0][7:0]vec_data;wire[4:0]vec_sub_flag;",
      "wire[W-1:0]responses_data[DEPTH];", "wire[DEPTH-1:0][W-1:0]packedEntries_data;",
      "logic[W-1:0]entries_q_data[DEPTH];logicentries_q_sub_flag[DEPTH];",
      "logic[DEPTH-1:0][W-1:0]comb_data;", "logic[4:0]vec_q_sub_flag;", "logic[7:0]staging_data[5];",
      "assignvec_data[2]={mem_data[0][5:4],mem_data[sel][0+:5],mem_sub_flag[0]};",
      "assignvec_sub_flag[2]=mem_data[sel][7];", "entries_q_sub_flag[sel]<=1'b1;",
      "entries_q_data[sel]<=comb_data[sel];", "vec_q_data[0]<=vec_data[1];",
      "for(integeri=0;i<DEPTH;i=i+1)begin", "comb_data[i]=responses_data[i];",
      "staging_sub_flag[i]=packedEntries_sub_flag[i];", "assignbundle_mem_data[0]='0;", "assignbundle_vec_data[1]='1;"
    )) assert(compact.contains(fragment), source)
    assert(source.contains("  assign word = {\n    mem_data[0],\n    mem_sub_flag[0]\n  };"), source)
    assert(source.contains("  assign {\n    vec_data[1],\n    vec_sub_flag[1]\n  } = word;"), source)
    assert(!source.contains("absent") && !source.contains("view_"), source)
    assert("(?m)^  (wire|logic) ".r.findAllIn(source).size == 21, source)
  }

  private def rawText(gen: => SvModule): String = {
    var text = ""
    SvExporter.emit {
      val m = gen
      text = SvRenderer.rawSource(m).text
      m
    }
    text
  }

  test("recursive bundle arrays keep native dimensions, leaf prefixes and declaration kinds") {
    class Inner extends SvBundle {
      val tag = SvBits(4)
      val valid = SvBool()
    }
    class Packed extends SvBundle {
      val lanes = SvVec(4, SvBits(8))
      val sub = Some(SvVec(3, new Inner))
    }
    class Outer extends Packed {
      val mem = Some(SvMem(2, SvBits(8)))
      val table = SvMem(2, new Inner)
      val deep = new SvBundle { val flags = SvMem(2, SvVec(3, SvBool())) }
      val absent = Option.when(false)(SvMem(2, new Inner))
    }
    class RecursiveArrays(N: SvIntParam = 3) extends SvModule {
      val clock = SvIO(Input(SvClock()))
      val sel = SvIO(Input(SvBits(2)))
      val local = new Outer
      val comb = SvWire(new Outer)
      val st_q = SvReg(new Outer)
      val arr = SvMem(N, new Outer)
      val arr_q = SvReg(SvMem(N, new Outer))
      val vec = SvVec(N, new Packed)
      val next = SvWire(SvVec(N, new Packed))
      val mm = SvMem(N, SvMem(3, new Inner))
      val mv = SvMem(N, SvVec(3, new Inner))
      val vv = SvVec(N, SvVec(3, new Inner))
      val word = SvBits(vec(0).getWidth)
      assert(vec(0).getWidth.size == 47)
      word := vec(0).asSvBits
      local.lanes(0) := arr(1).mem.get(1)
      arr(0).sub.get(2).tag := vec(1).sub.get(2).tag
      mm(0)(1).valid := vv(1)(2).valid
      local.table(sel).tag := mv(sel)(2).tag
      SvFor(0, N) { i =>
        SvFor(0, 2) { j =>
          arr(i).table(j).valid := arr_q(i).deep.flags(j)(i)
          vec(i).lanes(j) := arr(i).lanes(j)
        }
      }
      SvAlwaysComb {
        comb.mem.get(0) := local.lanes(sel)
        SvFor(0, N) { i => next(i).sub.get(1).tag := arr(i).table(0).tag }
      }
      SvAlwaysFF(clock) {
        st_q.table(1).tag := comb.table(0).tag
        SvFor(0, N) { i => arr_q(i).table(0).valid := arr(i).sub.get(sel).valid }
      }
    }
    val source = rawText(new RecursiveArrays())
    for ((kind, name) <- Seq("wire" -> "local", "logic" -> "comb", "logic" -> "st_q")) {
      for (line <- Seq(s"$kind [3:0][7:0] @lanes;", s"$kind [2:0][3:0] @sub_tag;",
        s"$kind [7:0] @mem [2];", s"$kind [3:0] @table_tag [2];", s"$kind @table_valid [2];",
        s"$kind [2:0] @deep_flags [2];")) assert(source.contains(line.replace("@", name + "_")), source)
    }
    for (line <- Seq(
      "wire [3:0][7:0] arr_lanes [N];", "wire [7:0] arr_mem [N] [2];", "wire arr_table_valid [N] [2];",
      "wire [3:0] arr_table_tag [N] [2];", "wire [2:0][3:0] arr_sub_tag [N];",
      "logic [2:0] arr_q_deep_flags [N] [2];", "wire [N - 1:0][3:0][7:0] vec_lanes;",
      "logic [N - 1:0][2:0][3:0] next_sub_tag;", "wire [3:0] mm_tag [N] [3];",
      "wire [2:0][3:0] mv_tag [N];", "wire [N - 1:0][2:0] vv_valid;",
      "assign word = {\n    vec_lanes[0],\n    vec_sub_tag[0],\n    vec_sub_valid[0]\n  };",
      "assign local_lanes[0] = arr_mem[1][1];", "assign arr_sub_tag[0][2] = vec_sub_tag[1][2];",
      "assign mm_valid[0][1] = vv_valid[1][2];", "assign local_table_tag[sel] = mv_tag[sel][2];",
      "assign arr_table_valid[i][j] = arr_q_deep_flags[i][j][i];", "assign vec_lanes[i][j] = arr_lanes[i][j];",
      "comb_mem[0] = local_lanes[sel];", "next_sub_tag[i][1] = arr_table_tag[i][0];",
      "st_q_table_tag[1] <= comb_table_tag[0];", "arr_q_table_valid[i][0] <= arr_sub_valid[i][sel];"
    )) assert(source.contains(line), source)
    assert(!source.contains("absent"), source)
  }

  test("flattened arrays use row-major offsets, folded sub-slices and single-bit bool selects") {
    class FlatArrays(M: SvIntParam = 2, N: SvIntParam = 4, W: SvIntParam = 8) extends SvModule {
      val sel = SvIO(Input(SvBits(2)))
      val single = SvFlatIO(Input(SvMem(1, SvBool())))
      val bitVec = SvIO(Input(SvVec(1, SvBits(1))))
      val io = SvIO(new SvBundle {
        val data = Input(SvVec(N, SvBits(W)))
        val flag = Some(Input(SvMem(N, SvBool())))
        val bytes = Input(SvMem(N, SvBits(8)))
        val mat = Output(SvMem(M, SvVec(N, SvBits(W))))
        val in = Flipped(SvMem(N, SvDecoupled(new Entry(W))))
        val out = Output(SvVec(N, new Entry(W)))
        val matrix = Input(SvMem(M, SvMem(N, new Entry(W))))
      })
      val tmp = SvWire(SvMem(N, SvBits(W)))
      val one = SvBool()
      val word = SvBits(W)
      val slice = SvBits(3)
      val snap = SvBits(W + 1)
      one := single(0) ^ bitVec(0) ^ io.flag.get(1)
      word := io.data(0) ^ io.data(2) ^ io.bytes(2) ^ io.data(sel)
      slice := io.data(sel)(4, 2) ^ io.data(1).range(sel, 3) ^ io.bytes(2).range(1, 3)
      snap := io.out(sel).asSvBits
      SvAlwaysComb {
        SvFor(0, N) { i => tmp(i) := io.data(i) }
      }
      SvFor(0, N) { i =>
        io.in(i).ready := io.flag.get(i) && io.in(i).valid
        io.out(i).asSvBits := io.in(i).bits.asSvBits
        io.mat(0)(i)(1, 0) := io.data(i)(2, 1)
        io.mat(0)(i)(2) := io.data(i)(3)
      }
      SvFor(0, M) { i =>
        SvFor(0, N) { j =>
          io.mat(i)(j) := SvMux(io.matrix(i)(j).sub.flag.get, io.matrix(i)(j).data, tmp(j))
        }
      }
    }
    val source = rawText(new FlatArrays())
    for (fragment <- Seq(
      "input wire [0:0] single,", "input wire [0:0] bitVec,", "input wire [N * W - 1:0] io_data,",
      "input wire [N - 1:0] io_flag,", "output wire [M * N * W - 1:0] io_mat,",
      "input wire [N - 1:0] io_in_valid,", "input wire [N * W - 1:0] io_in_bits_data,",
      "input wire [N - 1:0] io_in_bits_sub_flag,", "output wire [N - 1:0] io_in_ready,",
      "input wire [M * N * W - 1:0] io_matrix_data,", "input wire [M * N - 1:0] io_matrix_sub_flag",
      "assign one = single[0] ^ bitVec[0 +: 1] ^ io_flag[1];",
      "assign word = io_data[0 +: W] ^ io_data[2 * W +: W] ^ io_bytes[16 +: 8] ^ io_data[sel * W +: W];",
      "assign slice = io_data[sel * W + 2 +: 3] ^ io_data[W + sel +: 3] ^ io_bytes[17 +: 3];",
      "assign snap = {\n    io_out_data[sel * W +: W],\n    io_out_sub_flag[sel]\n  };",
      "for (integer i = 0; i < N; i = i + 1) begin\n      tmp[i] = io_data[i * W +: W];",
      "assign io_in_ready[i] = io_flag[i] && io_in_valid[i];",
      "assign {\n      io_out_data[i * W +: W],\n      io_out_sub_flag[i]\n    } = {\n" +
        "      io_in_bits_data[i * W +: W],\n      io_in_bits_sub_flag[i]\n    };",
      "assign io_mat[i * W +: 2] = io_data[i * W + 1 +: 2];", "assign io_mat[i * W + 2] = io_data[i * W + 3];",
      "assign io_mat[(i * N + j) * W +: W] = io_matrix_sub_flag[i * N + j] ? io_matrix_data[(i * N + j) * W +: W] : tmp[j];"
    )) assert(source.contains(fragment), source)
    assert(!source.contains("]["), source)
  }

  test("bulk connections match flattened fields by name and generated children drive indexed outputs") {
    class Link extends SvBundle {
      val streams = SvMem(3, SvDecoupled(new Entry))
      val flags = Output(SvVec(3, SvBool()))
    }
    class Child extends SvModule {
      val io = SvFlatIO(new Link)
    }
    class Pass extends SvModule {
      val a = SvIO(Input(SvBits(8)))
      val y = SvIO(Output(SvBits(8)))
      y := a
    }
    class Parent(N: SvIntParam = 3, W: SvIntParam = 8) extends SvModule {
      val io = SvIO(new Link)
      val in = SvIO(Input(SvMem(N, SvBits(W))))
      val out = SvIO(Output(SvVec(N, SvBits(W))))
      SvModule(new Child) { m => m.io <> io }
      SvFor(0, N) { i =>
        SvModule(new Pass) { m =>
          m.a := in(i)
          out(i) := m.y
        }
      }
    }
    val source = rawText(new Parent())
    for (name <- Seq("streams_valid", "streams_bits_data", "streams_bits_sub_flag", "streams_ready", "flags"))
      assert(source.contains(s".$name(io_$name)"), source)
    assert(source.contains(".a(in[i * W +: W]),\n      .y(out[i * W +: W])"), source)
  }

  test("generated children bulk-connect indexed streams, including nested array payloads") {
    class Payload extends SvBundle {
      val data = SvVec(2, SvBits(8))
      val flags = Some(SvMem(2, SvBool()))
    }
    class Forward extends SvModule {
      val in = SvIO(Flipped(SvDecoupled(new Payload)))
      val out = SvIO(SvDecoupled(new Payload))
      in <> out
    }
    class Streams(N: SvIntParam = 3) extends SvModule {
      val rx = SvIO(Flipped(SvMem(N, SvDecoupled(new Payload))))
      val tx = SvIO(SvMem(N, SvDecoupled(new Payload)))
      val tap = SvIO(Output(SvBits(8)))
      val forced = SvIO(Input(SvMem(N, Flipped(SvDecoupled(SvBool())))))
      SvFor(0, N) { i =>
        SvModule(new Forward) { m =>
          m.in <> rx(i)
          m.out.bits <> tx(i).bits
          tx(i).valid := m.out.valid
          m.out.ready := tx(i).ready
        }
      }
      tap := rx(2).bits.data(1)
    }
    val source = rawText(new Streams())
    for (line <- Seq(
      "input wire [N * 2 * 8 - 1:0] rx_bits_data,", "output wire [N * 2 - 1:0] tx_bits_flags,",
      "input wire [N - 1:0] forced_valid,", "input wire [N - 1:0] forced_ready",
      ".in_valid(rx_valid[i]),", ".in_bits_data(rx_bits_data[i * 16 +: 16]),",
      ".in_bits_flags(rx_bits_flags[i * 2 +: 2]),", ".in_ready(rx_ready[i]),",
      ".out_bits_data(tx_bits_data[i * 16 +: 16]),", ".out_bits_flags(tx_bits_flags[i * 2 +: 2]),",
      "assign tap = rx_bits_data[40 +: 8];"
    )) assert(source.contains(line), source)
  }

  test("child ports accept typed indexed bundles, genvar outputs and dynamic inputs") {
    class Pass extends SvModule {
      val in = SvIO(Input(new Entry))
      val out = SvIO(Output(new Entry))
      out.asSvBits := in.asSvBits
    }
    class Lanes(N: SvIntParam = 3) extends SvModule {
      val sel = SvIO(Input(SvBits(2)))
      val inputs = SvMem(N, new Entry)
      val results = SvVec(N + 2, new Entry)
      def connect(dst: Entry, src: Entry): Unit = {
        dst.data := src.data
        dst.sub.flag.get := src.sub.flag.get
      }
      def lane(in: SvExpr, out: SvExpr): Unit = {
        SvModule(new Pass) { child =>
          connect(child.in, inputs(in))
          connect(results(out), child.out)
        }
      }
      lane(0, 0)
      lane(sel, N + 1)
      SvFor(0, N, name = "gen_lane") { i => lane(i, i + 1) }
    }
    val source = SvExporter.emit(new Lanes()).last.text.replaceAll("\\s+", "")
    for ((in, out) <- Seq("0" -> "0", "sel" -> "N+1", "i" -> "i+1"); path <- Seq("data", "sub_flag")) {
      assert(source.contains(s".in_$path(inputs_$path[$in])"), source)
      assert(source.contains(s".out_$path(results_$path[$out])"), source)
    }
  }

  test("array bit views preserve symbolic dimensions and selections made before packing") {
    class Codec(N: SvIntParam = 4, W: SvIntParam = 8) extends SvModule {
      val in = SvIO(Input(SvMem(N, SvBits(W))))
      val out = SvIO(Output(SvVec(N, SvBits(W))))
      val sel = SvIO(Input(SvBits(2)))
      val mem = SvMem(N, SvVec(2, SvBits(W)))
      val vec = SvVec(N, SvBits(W))
      val tap = SvBool()
      SvFor(0, N, name = "gen_copy") { i =>
        mem(i)(0) := in(i)
        mem(i)(1) := ~in(i)
        vec(i) := mem(i)(1)
      }
      tap := mem(sel)(0)(3)
      val all = SvBits(N * 2 * W)
      all := mem.asSvBits
      out.asSvBits := vec.asSvBits
      assert(SvRenderer.expr(mem.asSvBits.widthExpr.get) == "N * 2 * W")
    }
    val source = rawText(new Codec(3))
    assert(source == rawText(new Codec(5)))
    for (line <- Seq("wire [N * 2 * W - 1:0] mem;", "assign mem[i * 2 * W +: W] = in[i * W +: W];",
      "assign vec[i * W +: W] = mem[(i * 2 + 1) * W +: W];", "assign tap = mem[sel * 2 * W + 3];",
      "assign all = mem;", "assign out = vec;")) assert(source.contains(line), source)
  }

  test("array bit views connect child ports and pack optional memory fields in bundle order") {
    class Pass extends SvModule {
      val in = SvIO(Input(SvMem(3, SvBits(8))))
      val out = SvIO(Output(SvVec(3, SvBits(8))))
      out.asSvBits := in.asSvBits
    }
    class MixedArrays(N: SvIntParam = 4) extends SvModule {
      class Mixed extends SvBundle {
        val lanes = SvVec(2, SvBool())
        val words = Some(SvMem(N, SvBits(8)))
      }
      val data = SvMem(4, new Mixed)
      val word = SvBits(data(1).getWidth)
      val copy = SvMem(3, SvBits(8))
      word := data(1).asSvBits
      assert(SvRenderer.expr(data(1).getWidth) == "2 + N * 8")
      assert(data(1).getWidth.size == 26)
      SvModule(new Pass) { child =>
        child.in.asSvBits := data(0).words.get.asSvBits
        copy.asSvBits := child.out.asSvBits
      }
    }
    val source = rawText(new MixedArrays(3))
    for (line <- Seq("data_words[N * 8 +: N * 8]", ".in(data_words[0 +: N * 8])", ".out(copy)"))
      assert(source.contains(line), source)
  }

  test("SvBundle getWidth and asSvBits preserve nested optional fields and symbolic widths") {
    class Packet(addrWidth: SvIntExpr, dataWidth: SvIntExpr) extends SvBundle {
      val addr = SvBits(addrWidth)
      val payload = Some(new SvBundle {
        val data = SvBits(dataWidth)
        val absent = Option.when(false)(SvBits(9))
        val flag = Some(SvBool())
      })
    }
    class Codec(ADDR_WIDTH: SvIntParam = 8, DATA_WIDTH: SvIntParam = 16) extends SvModule {
      val in = SvIO(Input(new Packet(ADDR_WIDTH, DATA_WIDTH)))
      val out = SvIO(Output(new Packet(ADDR_WIDTH, DATA_WIDTH)))
      val TOTAL = SvLocalParam(in.getWidth)
      val word = SvBits(in.getWidth)
      val snapshot = in.asSvBits
      word := in.asSvBits
      out.asSvBits := word
      assert(in.getWidth.value.contains(BigInt(12)))
      assert(SvRenderer.expr(snapshot.widthExpr.get) == "ADDR_WIDTH + DATA_WIDTH + 1")
      assert(new SvBundle {}.getWidth.constant.contains(BigInt(0)))
      val empty = SvIO(new SvBundle { val absent = Option.when(false)(SvBool()) })
      assert(empty.getWidth.constant.contains(BigInt(0)))
    }
    val source = SvExporter.emit(new Codec(4, 7)).last.text
    assert(source.contains("localparam integer TOTAL = ADDR_WIDTH + DATA_WIDTH + 1;"), source)
    assert(source.contains("wire [ADDR_WIDTH + DATA_WIDTH:0] word;"), source)
    assert(source.contains("  wire [ADDR_WIDTH + DATA_WIDTH:0] snapshot = {\n" +
      "    in_addr,\n    in_payload_data,\n    in_payload_flag\n  };"), source)
    assert(!source.contains("absent"), source)
  }

  test("asSvBits renders one short field per line and preserves surrounding alignment") {
    class Triple extends SvBundle {
      val a = SvBits(4)
      val b = SvBits(4)
      val c = SvBits(4)
    }
    class Sink extends SvModule {
      val io = SvIO(new SvBundle {
        val bits = Input(SvBits(12))
        val a = Input(SvBits(4))
        val second = Input(SvBits(4))
      })
    }
    class Codec extends SvModule {
      val in = SvFlatIO(Input(new Triple))
      val out = SvIO(Output(new Triple))
      val word = SvBits(12)
      val snapshot = in.asSvBits
      val x = SvBits(12)
      val longer = SvBits(12)
      val y = SvBits(12)
      val other = SvBits(12)
      x := SvCat(in.a, in.b, in.c)
      longer := snapshot
      word := in.asSvBits
      out.asSvBits := word
      y := word
      other := snapshot
      val sink = SvModule(new Sink) { child =>
        child.io.bits := in.asSvBits
        child.io.a := in.a
        child.io.second := in.b
      }
    }
    var raw = ""
    val source = SvExporter.emit {
      val module = new Codec
      raw = SvRenderer.rawSource(module).text
      module
    }.last.text
    val expected = """|  assign word = {
                      |    a,
                      |    b,
                      |    c
                      |  };
                      |  assign {
                      |    out_a,
                      |    out_b,
                      |    out_c
                      |  } = word;""".stripMargin.linesIterator.mkString("\n")
    for (text <- Seq(raw, source)) {
      assert(text.contains("\n" + expected + "\n"), text)
      assert(text.contains("\n  wire [11:0] snapshot = {\n    a,\n    b,\n    c\n  };\n"), text)
      assert(text.contains("\n    .io_bits({\n      a,\n      b,\n      c\n    }),\n"), text)
      assert(!text.contains("verilog_format") && !text.contains("__DSV_MULTILINE_KEEP__"), text)
    }
    assert(source.contains("  assign x      = {a, b, c};\n  assign longer = snapshot;\n"), source)
    assert(source.contains("  assign y     = word;\n  assign other = snapshot;\n"), source)
    assert(source.contains("    .io_a     (a),\n    .io_second(b)\n"), source)
  }

  test("asSvBits keeps one field per line for long LHS and RHS concatenations") {
    class Group extends SvBundle {
      val firstField = SvBool()
      val secondField = SvBool()
      val thirdField = SvBool()
      val finalField = SvBool()
    }
    class Payload extends SvBundle {
      val head = new Group
      val middle = Some(new Group)
      val tail = new Group
    }
    val source = SvExporter.emit(new SvModule {
      val in = SvIO(Input(new Payload))
      val out = SvIO(Output(new Payload))
      val word = SvBits(in.getWidth)
      word := in.asSvBits
      out.asSvBits := word
    }).last.text
    def fields(prefix: String): String = (for {
      group <- Seq("head", "middle", "tail")
      field <- Seq("firstField", "secondField", "thirdField", "finalField")
    } yield s"    ${prefix}_${group}_$field").mkString(",\n")
    assert(source.contains("\n  assign word = {\n" + fields("in") + "\n  };\n"), source)
    assert(source.contains("\n  assign {\n" + fields("out") + "\n  } = word;\n"), source)
    assert(!source.contains("verilog_format") && !source.contains("__DSV_MULTILINE_KEEP__"), source)
  }

  test("single-field asSvBits keeps the original width and lvalue without braces") {
    class Single extends SvBundle {
      val absent = Option.when(false)(SvBool())
      val data = Some(SvBits(5))
    }
    val source = SvExporter.emit(new SvModule {
      val in = SvIO(Input(new Single))
      val out = SvIO(Output(new Single))
      val word = SvBits(in.getWidth)
      assert(in.asSvBits.widthExpr.get.constant.contains(BigInt(5)))
      word := in.asSvBits
      out.asSvBits := word
    }).last.text
    assert(source.contains("wire [4:0] word;"), source)
    assert(source.contains("assign word     = in_data;"), source)
    assert(source.contains("assign out_data = word;"), source)
    assert(!source.contains("{"), source)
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

  test("SvValid in an SvBundle emits only valid and bits and propagates Flipped directions") {
    class Pipe extends SvModule {
      val io = SvIO(new SvBundle {
        val in = Flipped(SvValid(SvBits(8)))
        val out = SvValid(SvBits(8))
      })
      io.out.valid := io.in.valid
      io.out.bits := io.in.bits
    }
    val source = SvExporter.emit(new Pipe).last.text
    assert(source.contains("input  wire       io_in_valid,"))
    assert(source.contains("input  wire [7:0] io_in_bits,"))
    assert(source.contains("output wire       io_out_valid,"))
    assert(source.contains("output wire [7:0] io_out_bits"))
    assert(!source.contains("ready"))
  }

  test("SvBundle <> matches by name and honors nested directions on grouped and flat IO") {
    class Pipe extends SvModule {
      val in = SvIO(Flipped(new SvBundle {
        val stream = SvDecoupled(SvBits(8))
        val status = Some(SvValid(SvBool()))
        val absent = Option.when(false)(SvBool())
      }))
      val out = SvFlatIO(new SvBundle {
        val status = Some(SvValid(SvBool()))
        val stream = SvDecoupled(SvBits(8))
      })
      in <> out
      SvIO(new SvBundle {}) <> SvFlatIO(new SvBundle {})
    }
    val source = SvExporter.emit(new Pipe).last.text.replaceAll("\\s+", " ")
    assert(source.contains("assign stream_valid = in_stream_valid;"))
    assert(source.contains("assign stream_bits = in_stream_bits;"))
    assert(source.contains("assign in_stream_ready = stream_ready;"))
    assert(source.contains("assign status_valid = in_status_valid;"))
    assert(source.contains("assign status_bits = in_status_bits;"))
    assert(!source.contains("absent"))
  }

  test("SvBundle <> uses declared nets directly for child IO in either operand order") {
    class Link(width: SvIntExpr) extends SvBundle {
      val stream = SvDecoupled(SvBits(width))
      val flag = Some(SvBool())
    }
    class Stage(WIDTH: SvIntParam = 8) extends SvModule {
      val io = SvFlatIO(new SvBundle {
        val in = Flipped(new Link(WIDTH))
        val out = new Link(WIDTH)
      })
      io.out <> io.in
    }
    class Pipeline(N: SvIntParam = 8) extends SvModule {
      val upstream = SvIO(Flipped(new Link(N)))
      val downstream = SvIO(new Link(N))
      val lite = new Link(N)
      val lanes = SvMem(3, new Link(N))
      lanes(0) <> upstream
      downstream <> lanes(2)
      val first = SvModule(new Stage(N)) { m =>
        m.io.in <> lanes(0)
        lite <> m.io.out
      }
      val second = SvModule(new Stage(N)) { m =>
        m.io.in <> lite
        lanes(1) <> m.io.out
      }
      SvFor(1, 2, name = "gen_loop") { i =>
        SvModule(new Stage(N)) { m =>
          m.io.in <> lanes(i)
          lanes(i + 1) <> m.io.out
        }
      }
    }
    val source = rawText(new Pipeline()).replaceAll("\\s+", "")
    for (field <- Seq("stream_valid", "stream_ready", "stream_bits", "flag")) {
      assert(source.contains(s".out_$field(lite_$field)"), source)
      assert(source.contains(s".in_$field(lite_$field)"), source)
      assert(source.contains(s".out_$field(lanes_$field[i+1])"), source)
    }
    assert(source.contains("assignlanes_stream_bits[0]=upstream_stream_bits;"), source)
    assert(source.contains("assignupstream_stream_ready=lanes_stream_ready[0];"), source)
    assert(source.contains("assigndownstream_stream_valid=lanes_stream_valid[2];"), source)
    assert(source.contains("assignlanes_stream_ready[2]=downstream_stream_ready;"), source)
    assert(source.contains("wire[N-1:0]lite_stream_bits;"), source)
    assert(!source.contains("dsv_"), source)
  }

  test("SvBundle <> shares one net per sibling port and connects parent ports directly") {
    class Link(width: SvIntExpr) extends SvBundle {
      val stream = SvDecoupled(SvBits(width))
      val tag = Some(SvValid(SvBits(3)))
    }
    class Pipe(WIDTH: SvIntParam = 8) extends SvModule {
      val in = SvIO(Flipped(new Link(WIDTH)))
      val out = SvIO(new Link(WIDTH))
      out <> in
    }
    class Chain(N: SvIntParam = 8) extends SvModule {
      val upstream = SvIO(Flipped(new Link(N)))
      val downstream = SvIO(new Link(N))
      private var link: SvBundle = _
      val first = SvModule(new Pipe(N)) { p =>
        p.in <> upstream
        link = p.out
      }
      val second = SvModule(new Pipe(N)) { p =>
        link <> p.in
        downstream <> p.out
      }
      val dsv_out_stream_bits = SvIO(Output(SvBool()))
      dsv_out_stream_bits := upstream.stream.valid
    }
    val source = SvExporter.emit(new Chain).last.text.replaceAll("\\s+", "")
    for (field <- Seq("stream_valid", "stream_bits", "stream_ready", "tag_valid", "tag_bits")) {
      val wire = field match {
        case "stream_ready" => "dsv_in_stream_ready"
        case "stream_bits" => "dsv_out_stream_bits_1"
        case _ => s"dsv_out_$field"
      }
      assert(source.contains(s".in_$field(upstream_$field)"), source)
      assert(source.contains(s".out_$field(downstream_$field)"), source)
      assert(source.contains(s".out_$field($wire)"), source)
      assert(source.contains(s".in_$field($wire)"), source)
    }
    assert(source.contains("wire[N-1:0]dsv_out_stream_bits_1;"), source)
    assert(source.contains("wire[2:0]dsv_out_tag_bits;"), source)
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
                      |    casez (sel)
                      |      4'b1???: begin
                      |        unique casez (low)
                      |          1'b1: begin
                      |            out = 2'd3;
                      |          end
                      |          default: begin
                      |            out = 2'd2;
                      |          end
                      |        endcase
                      |      end
                      |      4'b01??, 4'b001?: begin
                      |        out = 2'd1;
                      |      end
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
                      |      if (!(!$isunknown(ptr) && $onehot(ptr))) begin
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
    class Formatted(WIDTH: SvIntParam = 8, DEPTH: SvIntParam = 4) extends SvModule {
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
