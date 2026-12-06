// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3._
import circt.stage.ChiselStage
import org.scalatest.funsuite.AnyFunSuite

class DsvValidationSpec extends AnyFunSuite {
  private def rejects(message: String)(gen: => SvModule): Unit = {
    val error = intercept[IllegalArgumentException](SvExporter.emit(gen))
    assert(error.getMessage.contains(message), error.getMessage)
  }

  private def rejectsInChisel(message: String)(gen: => SvModule): Unit = {
    val error = intercept[IllegalArgumentException] {
      ChiselStage.emitCHIRRTL(new RawModule { val cell = Module(gen) })
    }
    assert(error.getMessage.contains(message), error.getMessage)
  }

  test("DSV declarations cannot be mixed with external sources") {
    class Mixed(WIDTH: SvIntParam = 8) extends SvModule {
      addResource("/chisel3/BlackBoxMinus.v")
    }
    val mixed = Seq[() => SvModule](
      () => new SvModule {
        val in = SvIO(Input(SvBits(1)))
        setInline("mixed.sv", "module mixed; endmodule")
      },
      () => new Mixed(),
      () => new SvModule {
        SvInline("// DSV body")
        addPath("src/test/resources/chisel3/BlackBoxMinus.v")
      }
    )
    for (gen <- mixed) {
      rejects("cannot mix DSV content")(gen())
      rejectsInChisel("cannot mix DSV content")(gen())
    }
  }

  test("constructor and DSV parameters cannot share a name") {
    class Duplicate(WIDTH: SvIntParam = 8) extends SvModule(Map("WIDTH" -> IntParam(8)))
    rejects("Duplicate parameter WIDTH")(new Duplicate)
    rejectsInChisel("Duplicate parameter WIDTH")(new Duplicate)
  }

  test("SvBundle directions still reject Chisel Data") {
    assertDoesNotCompile("new SvBundle { val in = Input(UInt(8.W)) }")
  }

  test("Chisel handles and Chisel assignments are rejected in an SV module") {
    rejects("Cannot access Chisel handle inside an SvModule")(new SvModule {
      val out = SvIO(Output(SvBits(1)))
      out.chisel
    })
    rejects("Cannot access Chisel handle inside an SvModule")(new SvModule {
      val out = SvIO(Output(SvBits(1)))
      out := 0.U
    })
  }

  test("DSV operations on bound ports are rejected in a Chisel module") {
    class Top extends Module {
      val core = Module(new SvOHToUInt())
      core.io.in := 0.U

      def rejectsOp(op: => SvExpr): Unit = {
        val error = intercept[IllegalArgumentException](op)
        assert(error.getMessage.contains("DSV operation requires an active SvModule"))
      }
      rejectsOp(core.io.in + core.io.out)
      rejectsOp(!core.io.out)
      rejectsOp(core.io.in(0))
      rejectsOp(core.io.in.range(0, 1))
      rejectsOp(core.io.asSvBits)
      rejectsOp(core.io.in.asSvBits)
      rejectsOp(SvCat(core.io.in, core.io.out))
      rejectsOp(SvMux(core.io.out, core.io.in, core.io.out))
      rejectsOp(SvRepl(2, core.io.out))
      rejectsOp(SvSign(core.io.out))
      rejectsOp(SvIsUnknown(core.io.out))
      rejectsOp(SvOnehotChk(core.io.out))
      rejectsOp(SvOnehot0Chk(core.io.out))
      rejectsOp(SvZext(core.io.out, 2))
      rejectsOp(SvSext(core.io.out, 2))

      val error = intercept[IllegalArgumentException] { core.io.in := 0.svb }
      assert(error.getMessage.contains("DSV assignment outside SvModule requires bound SvIO ports"))
    }
    ChiselStage.emitCHIRRTL(new Top)
  }

  test("unsized decimal literals reject negative values") {
    intercept[IllegalArgumentException] { (-1).svb }
    intercept[IllegalArgumentException] { BigInt(-1).svb }
  }

  test("sized don't-care literals reject non-positive widths") {
    for (bad <- Seq(0, -1)) {
      val error = intercept[IllegalArgumentException] { SvDontCare(bad) }
      assert(error.getMessage.contains("SV literal width must be positive"), error.getMessage)
    }
  }

  test("symbolic parameter operations work outside an SV module") {
    val width = svInt(4) + 4
    val enabled = !(width < 8) && svBoolean(true)
    assert(SvMux(enabled, SvLog2Ceil(width), svInt(1)).value.contains(BigInt(3)))
  }

  test("parameter accessors preserve concrete values and check the Int range") {
    val n: SvIntParam = -3
    val big: SvIntParam = BigInt(1) << 64
    val flag: SvBoolParam = n < 0
    assert(n.getVal == -3 && n.getValOpt.contains(-3))
    assert(n.getBigInt == -3 && n.getBigIntOpt.contains(BigInt(-3)))
    assert(flag.getVal && flag.getValOpt.contains(true))
    assert(big.getBigInt == (BigInt(1) << 64) && big.getValOpt.isEmpty)
    assert(intercept[IllegalArgumentException](big.getVal).getMessage.contains("Int range"))

    class Checked(OP: SvIntParam = 0, ENABLE: SvBoolParam = true) extends SvModule {
      require(OP.getVal == 2 && !ENABLE.getVal, "invalid operation")
      assert(SvRenderer.expr(OP) == "OP" && SvRenderer.expr(ENABLE) == "ENABLE")
    }
    SvExporter.emit(new Checked(2, false))
    rejects("invalid operation")(new Checked())
  }

  test("a genvar and its comparisons remain symbolic inside the child module") {
    class Child(INDEX: SvIntParam = 0, FIRST: SvBoolParam = false) extends SvModule {
      assert(INDEX.getBigIntOpt.isEmpty && INDEX.getValOpt.isEmpty && FIRST.getValOpt.isEmpty)
      assert(intercept[IllegalArgumentException](INDEX.getBigInt).getMessage.contains("Symbolic"))
      assert(intercept[IllegalArgumentException](INDEX.getVal).getMessage.contains("Symbolic"))
      assert(intercept[IllegalArgumentException](FIRST.getVal).getMessage.contains("Symbolic"))
    }
    val sources = SvExporter.emit(new SvModule {
      SvFor(0, 3) { i => SvModule(new Child(i, i === 0))(_ => ()) }
    })
    val text = sources.last.text.filterNot(_.isWhitespace)
    assert(text.contains(".INDEX(i),.FIRST(i==0)"), text)
  }

  test("SvBundle getWidth and asSvBits reject nested clock and reset fields") {
    for (kind <- Seq("SvClock", "SvAsyncReset"); pack <- Seq(false, true)) {
      rejects(s"field 'edge' has type $kind, expected a bit-vector payload")(new SvModule {
        val in = SvIO(Input(new SvBundle {
          val data = SvBits(4)
          val control = Some(new SvBundle {
            val edge = if (kind == "SvClock") SvClock() else SvAsyncReset()
          })
        }))
        if (pack) in.asSvBits else in.getWidth
      })
    }
  }

  test("SvBundle asSvBits rejects empty payloads and writes to input leaves") {
    rejects("asSvBits requires at least one payload field")(new SvModule {
      val empty = SvIO(new SvBundle {})
      empty.asSvBits
    })
    rejects("asSvBits requires at least one payload field")(new SvModule {
      val empty = SvIO(new SvBundle { val absent = Option.when(false)(SvBits(4)) })
      empty.asSvBits
    })
    for (extra <- Seq(false, true)) {
      rejects("Cannot assign to an Input port")(new SvModule {
        val in = SvIO(Input(new SvBundle {
          val valid = SvBool()
          val data = Option.when(extra)(SvBits(4))
        }))
        in.asSvBits := SvFill0
      })
    }
  }

  for (process <- Seq("always", "always_ff", "always_comb", "always_latch", "initial")) {
    test(s"continuous wires cannot be assigned in $process") {
      rejects("Cannot assign to wire") {
        new SvModule {
          val clock = SvIO(Input(SvClock()))
          val value = SvBool()
          process match {
            case "always" => SvAlways(clock) { value := true.svb }
            case "always_ff" => SvAlwaysFF(clock) { value := true.svb }
            case "always_comb" => SvAlwaysComb { value := true.svb }
            case "always_latch" => SvAlwaysLatch { value := true.svb }
            case _ => SvInitial { value := true.svb }
          }
        }
      }
    }
  }

  test("procedural signal kinds reject assignments in other blocks") {
    rejects("Cannot assign to comb")(new SvModule {
      val value = SvWire(SvBool())
      SvAlwaysLatch { value := true.svb }
    })
    rejects("Cannot assign to latch")(new SvModule {
      val value = SvLatch(SvBool())
      SvAlwaysComb { value := true.svb }
    })
    rejects("Cannot assign to reg")(new SvModule {
      val value = SvReg(SvBool())
      value := true.svb
    })
    rejects("Cannot assign to reg")(new SvModule {
      val clock = SvIO(Input(SvClock()))
      val value = SvReg(SvBool())
      SvAlways(clock) { value := true.svb }
    })
  }

  test("casez requires a procedural block") {
    rejects("SvCaseZ requires a procedural block")(new SvModule {
      SvCaseZ(0.svb) { SvDefault {} }
    })
  }

  test("SvIs and SvDefault must be directly in a casez body") {
    val message = "SvIs/SvDefault requires an enclosing SvCaseZ body"
    rejects(message)(new SvModule {
      SvAlwaysComb { SvIs(0.svb) {} }
    })
    rejects(message)(new SvModule {
      SvAlwaysComb { SvDefault {} }
    })
    rejects(message)(new SvModule {
      SvAlwaysComb { SvCaseZ(0.svb) { SvIs(0.svb) { SvIs(0.svb) {} } } }
    })
    rejects(message)(new SvModule {
      SvAlwaysComb { SvCaseZ(0.svb) { SvIs(0.svb) { SvDefault {} } } }
    })
  }

  test("casez requires at least one item and rejects stray statements and items after SvDefault") {
    rejects("SvCaseZ body may only contain SvIs/SvDefault branches")(new SvModule {
      val out = SvWire(SvBool())
      SvAlwaysComb {
        SvCaseZ(0.svb) {
          out := false.svb
          SvDefault {}
        }
      }
    })
    rejects("Duplicate SvDefault in SvCaseZ")(new SvModule {
      SvAlwaysComb { SvCaseZ(0.svb) { SvDefault {}; SvDefault {} } }
    })
    rejects("SvIs cannot follow SvDefault in SvCaseZ")(new SvModule {
      SvAlwaysComb { SvCaseZ(0.svb) { SvDefault {}; SvIs(0.svb) {} } }
    })
    rejects("SvCaseZ requires at least one branch")(new SvModule {
      SvAlwaysComb { SvCaseZ(0.svb) {} }
    })
  }

  test("case validates procedural scope, branch order, and branch count") {
    rejects("SvCase requires a procedural block")(new SvModule {
      SvCase(0.svb) { SvDefault {} }
    })
    rejects("SvIs cannot follow SvDefault in SvCase")(new SvModule {
      SvAlwaysComb {
        SvCase(0.svb) {
          SvDefault {}
          SvIs(0.svb) {}
        }
      }
    })
    rejects("Duplicate SvDefault in SvCase")(new SvModule {
      SvAlwaysComb {
        SvCase(0.svb) {
          SvDefault {}
          SvDefault {}
        }
      }
    })
    rejects("SvCase requires at least one branch")(new SvModule {
      SvAlwaysComb { SvCase(0.svb) {} }
    })
  }

  test("procedural blocks reject both declarations and auto-named expressions") {
    rejects("Cannot declare a signal")(new SvModule {
      SvInitial { val forbidden = SvBool(); () }
    })
    rejects("Cannot name expression 'forbidden'")(new SvModule {
      val value = SvWire(SvBool())
      SvAlwaysComb { val forbidden = !value; value := forbidden }
    })
  }

  test("input writes, missing inputs and non-lvalue instance output targets are rejected") {
    rejects("Cannot assign to an Input")(new SvModule {
      val in = SvIO(Input(SvBool()))
      in := true.svb
    })
    rejects("Unconnected Input ports")(new SvModule {
      SvModule(new SvOHToUInt()) { _ => () }
    })
    rejects("must be an SV lvalue")(new SvModule {
      SvModule(new SvOHToUInt()) { child =>
        child.io.in := 0.svb(2)
        (true.svb | false.svb) := child.io.out
      }
    })
  }

  test("SvBundle <> rejects invalid local nets and ambiguous connections") {
    class Stage extends SvModule {
      val in = SvIO(Flipped(SvValid(SvBits(8))))
      val out = SvIO(SvValid(SvBits(8)))
      out <> in
    }
    rejects("requires bound SvIO")(new SvModule {
      val a = SvValid(SvBits(8))
      val b = SvValid(SvBits(8))
      a <> b
    })
    rejects("requires local wires")(new SvModule {
      val data = SvReg(SvValid(SvBits(8)))
      SvModule(new Stage) { m => data <> m.out }
    })
    rejects("requires a local wire")(new SvModule {
      val in = SvIO(Flipped(SvValid(SvBits(8))))
      val alias = new SvBundle { val valid = in.valid; val bits = in.bits }
      SvModule(new Stage) { m => m.in <> alias }
    })
    rejects("requires a local wire")(new SvModule {
      private var hidden: SvBundle = _
      SvIf(true.svb) { hidden = SvValid(SvBits(8)) }
      SvModule(new Stage) { m => m.in <> hidden }
    })
    rejects("constant or genvar index")(new SvModule {
      val sel = SvIO(Input(SvBool()))
      val lanes = SvMem(2, SvValid(SvBits(8)))
      SvModule(new Stage) { m => lanes(sel) <> m.out }
    })
  }

  test("SvBundle <> rejects empty local bundles, unindexed memories and wrappers of ports") {
    rejects("requires a nonempty local bundle")(new SvModule {
      val empty = new SvBundle {}
      empty <> SvIO(new SvBundle {})
    })
    rejects("indexed SvMem")(new SvModule {
      val local = SvMem(2, SvValid(SvBits(8)))
      local <> SvIO(Flipped(SvMem(2, SvValid(SvBits(8)))))
    })
    rejects("requires a local wire")(new SvModule {
      val in = SvIO(Input(SvBool()))
      val wrapper = new SvBundle { val flag = in }
      wrapper <> SvIO(new SvBundle { val flag = Output(SvBool()) })
    })
  }

  test("SvBundle <> rejects missing optional fields, different names and bundle vs leaf mismatches") {
    class Payload(tagged: Boolean) extends SvBundle {
      val data = SvBits(8)
      val tag = Option.when(tagged)(SvBits(3))
    }
    for (tagged <- Seq(true, false)) {
      rejects("field mismatch at root.bits")(new SvModule {
        val in = SvIO(Flipped(SvDecoupled(new Payload(tagged))))
        val out = SvIO(SvDecoupled(new Payload(!tagged)))
        in <> out
      })
    }
    rejects("left [foo], right [bar]")(new SvModule {
      val a = SvIO(new SvBundle { val foo = Input(SvBool()) })
      val b = SvIO(new SvBundle { val bar = Output(SvBool()) })
      a <> b
    })
    rejects("structure mismatch at root.bits")(new SvModule {
      val in = SvIO(Flipped(SvValid(SvBits(8))))
      val out = SvIO(SvValid(new Payload(false)))
      out <> in
    })
  }

  test("SvBundle <> rejects two drivers or two sinks relative to the current module") {
    class Pipe extends SvModule {
      val in = SvIO(Flipped(SvValid(SvBool())))
      val out = SvIO(SvValid(SvBool()))
      in <> out
    }
    rejects("both drivers")(new SvModule {
      val in = SvIO(Flipped(SvValid(SvBool())))
      SvModule(new Pipe) { child => child.out <> in }
    })
    rejects("both sinks")(new SvModule {
      val out = SvIO(SvValid(SvBool()))
      SvModule(new Pipe) { child => out <> child.in }
    })
    rejects("both drivers")(new SvModule {
      private var first: SvBundle = _
      SvModule(new Pipe) { child => first = child.out }
      SvModule(new Pipe) { child => first <> child.out }
    })
    rejects("both sinks")(new SvModule {
      val a = SvIO(SvDecoupled(SvBits(8)))
      val b = SvIO(SvDecoupled(SvBits(8)))
      a <> b
    })
  }

  test("SvBundle <> preserves instance connection and scope checks") {
    class Child extends SvModule {
      val in = SvIO(Flipped(SvValid(SvBool())))
    }
    rejects("already connected")(new SvModule {
      val in = SvIO(Flipped(SvValid(SvBool())))
      SvModule(new Child) { child =>
        child.in.valid := in.valid
        child.in <> in
      }
    })
    rejects("another scope")(new SvModule {
      val in = SvIO(Flipped(SvValid(SvBool())))
      private var nested: SvBundle = _
      SvIf(true.svb) { SvModule(new Child) { child => nested = child.in } }
      in <> nested
    })
  }

  test("cycles and conflicting raw inline or fixed-defName definitions fail before sources are published") {
    class Recursive extends SvModule {
      SvModule(new Recursive)(_ => ())
    }
    rejects("Cyclic SV dependency")(new Recursive)
    class FixedLeaf(state: Boolean) extends SvModule {
      override protected[chisel3] def defName = "FixedLeaf"
      val out = SvIO(Output(SvBool()))
      out := state.svb
    }
    rejects("Conflicting SV definitions for FixedLeaf")(new SvModule {
      SvModule(new FixedLeaf(true))(_ => ())
      SvModule(new FixedLeaf(false))(_ => ())
    })
    val tmpDir = java.nio.file.Files.createTempDirectory("dsv-inline-conflict")
    try {
      val inlineConflict = intercept[IllegalArgumentException] {
        SvExporter.exportAllToDir(
          tmpDir,
          Seq(
            () => new SvModule { setInline("RawLeaf.sv", "module RawLeaf; assign a = 1'b1; endmodule\n") },
            () => new SvModule { setInline("RawLeaf.sv", "module RawLeaf; assign a = 1'b0; endmodule\n") }
          )
        )
      }
      assert(inlineConflict.getMessage.contains("Conflicting SV definitions for RawLeaf"))
    } finally {
      java.nio.file.Files.deleteIfExists(tmpDir)
    }
  }

  test("same-named DSV definitions deduplicate identical content and rename distinct content") {
    class Leaf(state: Boolean) extends SvModule {
      val out = SvIO(Output(SvBool()))
      out := state.svb
    }
    val sources = SvExporter.emit(new SvModule {
      override def desiredName = "Parent"
      SvModule(new Leaf(true))(_ => ())
      SvModule(new Leaf(true))(_ => ())
      SvModule(new Leaf(false))(_ => ())
      SvModule(new Leaf(false))(_ => ())
    })
    assert(sources.map(_.moduleName) == Seq("Leaf", "Leaf_1", "Parent"))
    assert(sources.map(_.fileName) == Seq("Leaf.sv", "Leaf_1.sv", "Parent.sv"))
    assert(sources.last.text.contains("Leaf "))
    assert(sources.last.text.contains("Leaf_1 "))
  }

  test("packed dimensions reject unpacked arrays through nested and optional bundle fields") {
    class Mixed extends SvBundle {
      val more = Some(new SvBundle { val mem = SvMem(2, SvBool()) })
    }
    for (kind <- Seq("direct", "nested", "bundle", "bundleMem")) {
      rejects("Packed SvVec cannot contain unpacked SvMem")(new SvModule {
        kind match {
          case "direct" => SvVec(2, SvMem(2, SvBool()))
          case "nested" => SvVec(2, new Mixed)
          case "bundle" => SvVec(2, new SvBundle { val data = Some(SvMem(2, SvValid(SvBool()))) })
          case "bundleMem" => SvVec(2, SvMem(2, SvValid(SvBool())))
        }
      })
    }
  }

  test("array IO rejects clocks and asynchronous resets at any depth") {
    for (clock <- Seq(true, false); nested <- Seq(true, false)) {
      def invalid = new SvModule {
        def edge = if (clock) SvClock() else SvAsyncReset()
        if (nested) SvFlatIO(Input(SvMem(2, new SvBundle { val control = Some(edge) })))
        else SvIO(Input(SvVec(2, edge)))
      }
      val message = if (clock) "SvClock" else "SvAsyncReset"
      rejects(message)(invalid)
      rejectsInChisel(message)(invalid)
    }
  }

  test("array bit views preserve the assignment rules of their backing declarations") {
    for (mem <- Seq(false, true)) {
      def lanes: SvArray = if (mem) SvMem(3, SvBits(4)) else SvVec(3, SvBits(4))
      rejects("Cannot assign to an Input port")(new SvModule {
        val in = SvIO(Input(lanes))
        in.asSvBits(2) := false.svb
      })
      rejects("Cannot assign to reg")(new SvModule {
        val data = SvReg(lanes)
        data.asSvBits := SvFill0
      })
    }
  }

  test("flattened array lvalues retain input directions and child output index restrictions") {
    class Source extends SvModule {
      val out = SvIO(Output(SvBool()))
      out := true.svb
    }
    rejects("constant or genvar index")(new SvModule {
      val sel = SvIO(Input(SvBits(1)))
      val out = SvIO(Output(SvMem(2, SvValid(SvBool()))))
      class Producer extends SvModule {
        val payload = SvIO(Output(SvValid(SvBool())))
      }
      SvModule(new Producer) { m => out(sel) <> m.payload }
    })
    for (target <- Seq("flag", "slice", "nested", "field", "packed")) {
      def invalid(child: Boolean) = new SvModule {
        val sel = SvIO(Input(SvBits(1)))
        val io = SvIO(new SvBundle {
          val flag = SvVec(2, SvBool())
          val data = Some(SvMem(2, SvBits(4)))
          val mat = SvMem(2, SvVec(2, SvBool()))
          val payload = SvVec(2, SvValid(SvBits(4)))
          if (!child) SvInput(this)
        })
        def connect(rhs: SvExpr): Unit = target match {
          case "flag" => io.flag(sel) := rhs
          case "slice" => io.data.get(sel)(0) := rhs
          case "nested" => io.mat(sel)(1) := rhs
          case "field" => io.payload(sel).valid := rhs
          case "packed" => io.payload(sel).asSvBits := rhs
        }
        if (child) SvModule(new Source) { m => connect(m.out) }
        else connect(SvFill0)
      }
      rejects("Cannot assign to an Input")(invalid(false))
      rejects("constant or genvar index")(invalid(true))
    }
  }

  test("bundle arrays and local logic require nonempty bit-vector payloads") {
    for (kind <- Seq("mem", "vec", "reg", "wire"); invalid <- Seq("SvClock", "SvAsyncReset", "empty")) {
      val message = if (invalid == "empty") "at least one payload field" else s"field 'bad' has type $invalid"
      rejects(message)(new SvModule {
        class Invalid extends SvBundle {
          val sub = new SvBundle {
            val bad = Option.when(invalid != "empty")(if (invalid == "SvClock") SvClock() else SvAsyncReset())
          }
        }
        kind match {
          case "mem" => SvMem(2, new Invalid)
          case "vec" => SvVec(2, new Invalid)
          case "reg" => SvReg(new Invalid)
          case "wire" => SvWire(new Invalid)
        }
      })
    }
  }

  test("indexed bundle views require an active SvModule and cannot be redeclared") {
    class Arrays extends SvModule {
      val mem = SvMem(2, SvValid(SvBits(4)))
      val vec = SvVec(2, SvValid(SvBits(4)))
    }
    ChiselStage.emitCHIRRTL(new RawModule {
      val arrays = Module(new Arrays)
      for (array <- Seq(arrays.mem, arrays.vec)) {
        val error = intercept[IllegalArgumentException](array(0))
        assert(error.getMessage.contains("requires an active SvModule"))
      }
    })
    rejects("already declared")(new Arrays { val bad = SvReg(mem(0)) })
    rejects("already declared")(new Arrays { val bad = SvIO(vec(0)) })
    rejects("Cannot assign to reg")(new SvModule {
      val entries = SvReg(SvMem(2, SvValid(SvBits(4))))
      entries(1).asSvBits := SvFill0
    })
  }

  test("child output targets check the backing declaration and every index") {
    class Source extends SvModule {
      val out = SvIO(Output(SvBool()))
      out := true.svb
    }
    for (target <- Seq("field", "slice", "concat", "loop", "arithmetic")) {
      rejects("constant or genvar index")(new SvModule {
        val mem = SvMem(2, SvValid(SvBits(4)))
        val vec = SvVec(2, SvValid(SvBits(4)))
        val sel = SvIO(Input(SvBits(1)))
        private var escaped: SvLoopVar = _
        SvAlwaysComb { SvFor(0, 2) { i => escaped = i } }
        SvModule(new Source) { child =>
          target match {
            case "field" => mem(sel).valid := child.out
            case "slice" => vec(sel).bits(0) := child.out
            case "concat" => mem(sel).asSvBits := child.out
            case "loop" => vec(escaped).valid := child.out
            case "arithmetic" => mem(escaped + 1).valid := child.out
          }
        }
      })
    }
    rejects("Cannot assign to comb")(new SvModule {
      val vec = SvWire(SvVec(2, SvValid(SvBool())))
      SvModule(new Source) { child => vec(0).valid := child.out }
    })
    class WithMemory extends Source {
      val privateMem = SvMem(2, SvValid(SvBool()))
    }
    rejects("belongs to another scope")(new SvModule {
      SvModule(new WithMemory) { child => child.privateMem(0).valid := child.out }
    })
  }
}
