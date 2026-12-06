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
    val mixed = Seq[() => SvModule](
      () => new SvModule {
        val in = SvIO(Input(SvBits(1)))
        setInline("mixed.sv", "module mixed; endmodule")
      },
      () => new SvModule {
        val WIDTH = SvParam(8, 8)
        addResource("/chisel3/BlackBoxMinus.v")
      },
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
    class Duplicate extends SvModule(Map("WIDTH" -> IntParam(8))) {
      val WIDTH = SvParam(8, 8)
    }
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
      rejectsOp(SvCat(core.io.in, core.io.out))
      rejectsOp(SvMux(core.io.out, core.io.in, core.io.out))
      rejectsOp(SvRepl(2, core.io.out))
      rejectsOp(SvSign(core.io.out))
      rejectsOp(SvOnehotChk(core.io.out))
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

  test("optional SV IO bundle fields reject packed and unpacked arrays") {
    def packed = new SvModule {
      val io = SvIO(new SvBundle {
        val invalid = Some(SvVec(2, SvBits(4)))
      })
    }
    def unpacked = new SvModule {
      val io = SvFlatIO(new SvBundle {
        val invalid = Some(SvMem(2, SvBits(4)))
      })
    }
    rejects("cannot be SvVec")(packed)
    rejects("cannot be SvMem")(unpacked)
    rejectsInChisel("cannot be SvVec")(packed)
    rejectsInChisel("cannot be SvMem")(unpacked)
  }

  test("packed and unpacked arrays reject bundles and packed arrays reject memories at compile time") {
    assertDoesNotCompile("SvVec(2, SvMem(2, SvBool()))")
    assertDoesNotCompile("SvVec(2, new SvBundle {})")
    assertDoesNotCompile("SvMem(2, new SvBundle {})")
  }

  test("SV IO and bundles reject packed and unpacked arrays") {
    assertDoesNotCompile("SvIO(SvVec(2, SvBits(4)))")
    assertDoesNotCompile("SvIO(SvMem(2, SvBits(4)))")
    assertDoesNotCompile("SvFlatIO(SvVec(2, SvBits(4)))")
    assertDoesNotCompile("SvInput(SvVec(2, SvBits(4)))")
    assertDoesNotCompile("SvOutput(SvMem(2, SvBits(4)))")
    assertDoesNotCompile("SvDecoupled(SvVec(2, SvBits(4)))")
    assertDoesNotCompile("SvDecoupled(SvMem(2, SvBits(4)))")
    rejects("cannot be SvVec")(new SvModule {
      val io = SvIO(SvDecoupled(new SvBundle {
        val bad = SvVec(2, SvBits(4))
      }))
    })
    rejects("cannot be SvVec")(new SvModule {
      val io = SvIO(new SvBundle {
        val ok = Input(SvBits(4))
        val bad = SvVec(2, SvBits(4))
      })
    })
    rejects("cannot be SvMem")(new SvModule {
      val io = SvFlatIO(new SvBundle {
        val nested = new SvBundle {
          val bad = SvMem(2, SvBits(4))
        }
      })
    })
  }
}
