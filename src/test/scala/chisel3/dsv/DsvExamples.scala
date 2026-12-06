// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3._
import chisel3.util._

private[dsv] class SvSpecializedLeaf(state: Boolean) extends SvModule {
  val out = SvIO(Output(SvBool()))
  out := state.svb
}

private[dsv] class SvSpecializedCell(state: Boolean) extends SvModule {
  val out = SvIO(Output(SvBool()))
  val leaf = SvModule(new SvSpecializedLeaf(state)) { child => out := child.out }
}

private[dsv] class SvOptionalPorts extends SvModule {
  class Ports extends SvBundle {
    val in: Option[SvBool] = Some(Input(SvBool()))
    val missing = Option.when(false)(Output(SvBool()))
    val out: Option[SvBool] = Some(Output(SvBool()))
    val metadata = Some("ignored")
  }
  class Empty extends SvBundle {
    val absent = Option.when(false)(Input(SvBool()))
  }
  val grouped = SvIO(new Ports)
  val flat = SvFlatIO(new Ports)
  val emptyGrouped = SvIO(new Empty)
  val emptyFlat = SvFlatIO(new Empty)
  grouped.out.get := grouped.in.get
  flat.out.get := flat.in.get
}

class SvFastQueueD1(
  dataWidth: SvIntArg  = 32,
  pipe:      SvBoolArg = true,
  flow:      SvBoolArg = false,
  cleanOut:  SvBoolArg = false
) extends SvModule {
  SvFileHeader("// VCS coverage exclude_file")

  val DATA_WIDTH = SvParam(dataWidth, 32)
  val PIPE       = SvParam(pipe, true)
  val FLOW       = SvParam(flow, false)
  val CLEAN_OUT  = SvParam(cleanOut, false)

  val io = SvIO(new SvBundle {
    val enq       = Flipped(SvDecoupled(SvBits(DATA_WIDTH)))
    val deq       = SvDecoupled(SvBits(DATA_WIDTH))
    val waterline = Output(SvBits(2))
    val count     = Output(SvBool())
    val free      = Output(SvBool())
  })
  val clock = SvIO(Input(SvClock()))
  val reset = SvIO(Input(SvAsyncReset()))

  val outv      = SvReg(SvBool())
  val outd      = SvReg(SvBits(DATA_WIDTH))
  val waterline = SvReg(SvBits(2))

  val enq_en   = SvBool()
  val enq_fire = io.enq.valid && enq_en
  val deq_fire = io.deq.valid && io.deq.ready
  val bypass   = SvBool()
  val deq_bits = SvBits(DATA_WIDTH)

  io.waterline := waterline

  SvIf(PIPE, "pipe_enabled") {
    enq_en := !outv || io.deq.ready
  }.SvElse("pipe_disabled") {
    enq_en := !outv
  }

  SvIf(CLEAN_OUT, "clean_out_enabled") {
    deq_bits := SvMux(outv, outd, 0.svb(DATA_WIDTH))
  }.SvElse("clean_out_disabled") {
    deq_bits := outd
  }

  SvIf(FLOW, "flow_enabled") {
    bypass       := !outv && enq_fire && io.deq.ready
    io.deq.valid := outv || io.enq.valid
    io.deq.bits  := SvMux(!outv, io.enq.bits, deq_bits)
  }.SvElse("flow_disabled") {
    bypass       := 0.svb(1)
    io.deq.valid := outv
    io.deq.bits  := deq_bits
  }

  io.enq.ready := enq_en

  SvAlwaysFF(clock, reset) {
    SvIf(reset) {
      waterline := "b01".svb
    }.SvElif(enq_fire && !deq_fire) {
      waterline := "b10".svb
    }.SvElif(deq_fire && !enq_fire) {
      waterline := "b01".svb
    }
  }

  val u_count = SvModule(new SvOHToUInt(2)) { m =>
    m.io.in  := waterline
    io.count := m.io.out
  }

  val u_free = SvModule(new SvOHToUInt(2)) { m =>
    m.io.in := SvCat(waterline(0), waterline(1))
    io.free := m.io.out
  }

  SvAlwaysFF(clock, reset) {
    SvIf(reset) {
      outv := 0.svb(1)
    }.SvElse {
      outv := (outv && !deq_fire) || (enq_fire && !bypass)
    }
  }

  SvAlwaysFF(clock) {
    SvIf(enq_fire && !bypass) {
      outd := io.enq.bits
    }
  }
}

class FastQueueD1(
  dataWidth: Int     = 32,
  pipe:      Boolean = true,
  flow:      Boolean = false,
  cleanOut:  Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val enq       = Flipped(Decoupled(UInt(dataWidth.W)))
    val deq       = Decoupled(UInt(dataWidth.W))
    val waterline = Output(UInt(2.W))
    val count     = Output(Bool())
    val free      = Output(Bool())
  })

  val core = Module(new SvFastQueueD1(dataWidth, pipe, flow, cleanOut))
  core.io.chisel    <> io
  core.clock.chisel := clock
  core.reset.chisel := reset.asAsyncReset
}

class SvFastQueueDN(
  dataWidth: SvIntArg  = 32,
  depth:     SvIntArg  = 4,
  flow:      SvBoolArg = false,
  cleanOut:  SvBoolArg = false
) extends SvModule {
  SvFileHeader("// VCS coverage exclude_file")

  val DATA_WIDTH = SvParam(dataWidth, 32)
  val DEPTH      = SvParam(depth, 4)
  val FLOW       = SvParam(flow, false)
  val CLEAN_OUT  = SvParam(cleanOut, false)

  val io = SvIO(new SvBundle {
    val enq       = Flipped(SvDecoupled(SvBits(DATA_WIDTH)))
    val deq       = SvDecoupled(SvBits(DATA_WIDTH))
    val waterline = Output(SvBits(DEPTH + 1))
    val count     = Output(SvBits(SvLog2Ceil(DEPTH + 1)))
    val free      = Output(SvBits(SvLog2Ceil(DEPTH + 1)))
  })
  val clock = SvIO(Input(SvClock()))
  val reset = SvIO(Input(SvAsyncReset()))

  val MEM_DEPTH = SvLocalParam(DEPTH - 2)

  val enqv      = SvReg(SvBool())
  val deqv      = SvReg(SvBool())
  val enqd      = SvReg(SvBits(DATA_WIDTH))
  val deqd      = SvReg(SvBits(DATA_WIDTH))
  val waterline = SvReg(SvBits(DEPTH + 1))

  val mem          = SvReg(SvMem(MEM_DEPTH, SvBits(DATA_WIDTH)))
  val mem_wr_ptr_v = SvReg(SvBits(MEM_DEPTH))
  val mem_rd_ptr_v = SvReg(SvBits(MEM_DEPTH))
  val mem_wr_ptr_f = SvReg(SvBool())
  val mem_rd_ptr_f = SvReg(SvBool())

  val mem_read_inputs    = SvBits(MEM_DEPTH * DATA_WIDTH)
  val reversed_waterline = SvBits(DEPTH + 1)
  val store              = SvBool()
  val empty              = waterline(0)
  val full               = waterline(DEPTH)
  val mem_ptr_equal      = mem_wr_ptr_v === mem_rd_ptr_v
  val mem_empty          = mem_ptr_equal && (mem_wr_ptr_f === mem_rd_ptr_f)
  val mem_full           = mem_ptr_equal && (mem_wr_ptr_f =/= mem_rd_ptr_f)
  val enq_fire           = io.enq.valid && io.enq.ready
  val deq_fire           = io.deq.valid && io.deq.ready
  val mem_rd_ptr_mv      = deq_fire && !mem_empty
  val enq_to_deq         = deq_fire && mem_empty && enqv
  val mem_wr_ptr_mv      = enqv && !enq_to_deq && (!mem_full || mem_rd_ptr_mv)
  val input_to_deq       = store && (!deqv || (deq_fire && mem_empty && !enqv))
  val input_to_enq       = store && !input_to_deq
  val deqd_write         = mem_rd_ptr_mv || enq_to_deq || input_to_deq
  val deq_bits           = SvBits(DATA_WIDTH)
  val mem_read_data      = SvBits(DATA_WIDTH)

  io.waterline := waterline

  SvIf(CLEAN_OUT, "clean_out_enabled") {
    deq_bits := SvMux(deqv, deqd, 0.svb(DATA_WIDTH))
  }.SvElse("clean_out_disabled") {
    deq_bits := deqd
  }

  SvIf(FLOW, "flow_enabled") {
    store        := enq_fire && !(empty && io.deq.ready)
    io.deq.valid := deqv || io.enq.valid
    io.deq.bits  := SvMux(!deqv, io.enq.bits, deq_bits)
  }.SvElse("flow_disabled") {
    store        := enq_fire
    io.deq.valid := deqv
    io.deq.bits  := deq_bits
  }

  SvFor(0, MEM_DEPTH, _ + 1, "gen_mem_pack") { i =>
    mem_read_inputs.range(i * DATA_WIDTH, DATA_WIDTH) := mem(i)
  }

  val u_mem_read = SvModule(new SvMux1H(DATA_WIDTH, MEM_DEPTH)) { m =>
    m.io.sel      := mem_rd_ptr_v
    m.io.in       := mem_read_inputs
    mem_read_data := m.io.out
  }

  io.enq.ready := !full

  SvAlwaysFF(clock, reset) {
    SvIf(reset) {
      enqv         := 0.svb(1)
      deqv         := 0.svb(1)
      waterline    := SvCat(SvRepl(DEPTH, 0.svb(1)), 1.svb(1))
      mem_wr_ptr_v := SvCat(SvRepl(MEM_DEPTH - 1, 0.svb(1)), 1.svb(1))
      mem_rd_ptr_v := SvCat(SvRepl(MEM_DEPTH - 1, 0.svb(1)), 1.svb(1))
      mem_wr_ptr_f := 0.svb(1)
      mem_rd_ptr_f := 0.svb(1)
    }.SvElse {
      enqv := (enqv && !enq_to_deq && !mem_wr_ptr_mv) || input_to_enq
      deqv := (deqv && !deq_fire) || mem_rd_ptr_mv || enq_to_deq || input_to_deq

      SvIf(enq_fire && !deq_fire) {
        waterline := SvCat(waterline(DEPTH - 1, 0), 0.svb(1))
      }.SvElif(deq_fire && !enq_fire) {
        waterline := SvCat(0.svb(1), waterline(DEPTH, 1))
      }

      SvIf(mem_wr_ptr_mv) {
        mem_wr_ptr_v := SvCat(mem_wr_ptr_v(MEM_DEPTH - 2, 0), mem_wr_ptr_v(MEM_DEPTH - 1))
        mem_wr_ptr_f := mem_wr_ptr_f ^ mem_wr_ptr_v(MEM_DEPTH - 1)
      }
      SvIf(mem_rd_ptr_mv) {
        mem_rd_ptr_v := SvCat(mem_rd_ptr_v(MEM_DEPTH - 2, 0), mem_rd_ptr_v(MEM_DEPTH - 1))
        mem_rd_ptr_f := mem_rd_ptr_f ^ mem_rd_ptr_v(MEM_DEPTH - 1)
      }
    }
  }

  SvFor(0, DEPTH + 1, _ + 1, "gen_reverse_waterline") { n =>
    n.suggestName("n")
    reversed_waterline(n) := waterline(DEPTH - n)
  }

  val u_count = SvModule(new SvOHToUInt(DEPTH + 1)) { m =>
    m.io.in  := waterline
    io.count := m.io.out
  }

  val u_free = SvModule(new SvOHToUInt(DEPTH + 1)) { m =>
    m.io.in := reversed_waterline
    io.free := m.io.out
  }

  SvAlwaysFF(clock) {
    SvIf(deqd_write) {
      SvIf(mem_rd_ptr_mv) {
        deqd := mem_read_data
      }.SvElif(enq_to_deq) {
        deqd := enqd
      }.SvElse {
        deqd := io.enq.bits
      }
    }
    SvIf(input_to_enq) {
      enqd := io.enq.bits
    }
    SvFor(0, MEM_DEPTH, _ + 1) { i =>
      SvIf(mem_wr_ptr_mv && mem_wr_ptr_v(i)) {
        mem(i) := enqd
      }
    }
  }
}

class FastQueueDN[T <: Data](
  gen:      T,
  depth:    Int     = 4,
  flow:     Boolean = false,
  cleanOut: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val enq       = Flipped(Decoupled(gen))
    val deq       = Decoupled(gen)
    val waterline = Output(UInt((depth + 1).W))
    val count     = Output(UInt(log2Ceil(depth + 1).W))
    val free      = Output(UInt(log2Ceil(depth + 1).W))
  })

  val core = Module(new SvFastQueueDN(gen.getWidth, depth, flow, cleanOut))
  core.clock.chisel        := clock
  core.reset.chisel        := reset.asAsyncReset
  core.io.enq.valid.chisel := io.enq.valid
  core.io.enq.bits.chisel  := io.enq.bits.asUInt
  io.enq.ready             := core.io.enq.ready.chisel

  io.deq.valid             := core.io.deq.valid.chisel
  io.deq.bits              := core.io.deq.bits.chisel.asTypeOf(gen)
  core.io.deq.ready.chisel := io.deq.ready

  io.waterline := core.io.waterline.chisel
  io.count     := core.io.count.chisel
  io.free      := core.io.free.chisel
}

class SvOHToUInt(inputSize: SvIntArg = 2) extends SvModule {
  SvFileHeader("// VCS coverage exclude_file")

  val INPUT_SIZE  = SvParam(inputSize, 2)
  val INDEX_WIDTH = SvLocalParam(SvMux(INPUT_SIZE > 1, SvLog2Ceil(INPUT_SIZE), 1))

  val io = SvIO(new SvBundle {
    val in  = Input(SvBits(INPUT_SIZE))
    val out = Output(SvBits(SvMux(INPUT_SIZE > 1, SvLog2Ceil(INPUT_SIZE), 1)))
  })

  val selected = SvMem(INDEX_WIDTH, SvBits(INPUT_SIZE))

  SvFor(0, INDEX_WIDTH, _ + 1, "gen_index_bit") { b =>
    b.suggestName("b")
    SvFor(0, INPUT_SIZE, _ + 1, "gen_lane") { i =>
      selected(b)(i) := SvMux(((i >> b) & 1) =/= 0, io.in(i), 0.svb(1))
    }
    io.out(b) := selected(b).orR
  }
}

class SvBitSynchronizer(
  stage:      SvIntArg  = 3,
  needReset:  SvBoolArg = false,
  resetValue: SvBoolArg = false
) extends SvModule {
  val STAGE       = SvParam(stage, 3)
  val NEED_RESET  = SvParam(needReset, false)
  val RESET_VALUE = SvParam(resetValue, false)

  val clock = SvIO(Input(SvClock()))
  val reset = SvIO(Input(SvAsyncReset()))
  val io = SvIO(new SvBundle {
    val in  = Input(SvBool())
    val out = Output(SvBool())
  })

  val sync_reg      = SvReg(SvBits(STAGE)).attr("ASYNC_REG", "TRUE")
  val sync_reg_next = SvBits(STAGE)

  io.out := sync_reg(0)

  SvIf(STAGE > 1, "gen_multi_stage") {
    sync_reg_next := SvCat(io.in, sync_reg(STAGE - 1, 1))
  }.SvElse("gen_single_stage") {
    sync_reg_next := io.in
  }

  SvIf(NEED_RESET, "gen_reset") {
    SvAlwaysFF(clock, reset.negative) {
      SvIf(!reset) {
        sync_reg := SvRepl(STAGE, RESET_VALUE)
      }.SvElse {
        sync_reg := sync_reg_next
      }
    }
  }.SvElse("gen_no_reset") {
    SvAlwaysFF(clock) {
      sync_reg := sync_reg_next
    }
  }
}

class ClockGate extends SvModule {
  SvFileHeader("// VCS coverage exclude_file")

  val io = SvFlatIO(new SvBundle {
    val TE = Input(SvBool())
    val E  = Input(SvBool())
    val CK = Input(SvClock())
    val Q  = Output(SvClock())
  })

  SvIfDef("SYNTHESIS") {
    io.Q := io.CK
  }.SvElif("BYPASS_CLOCKGATE") {
    io.Q := io.CK
  }.SvElse {
    val EN = SvLatch(SvBool())
    SvAlwaysLatch {
      SvIf(!io.CK) {
        EN := io.TE | io.E
      }
    }
    io.Q := io.CK & EN
  }
}

class SvSyntaxShowcase(width: SvIntArg = 8, lanes: SvIntArg = 4) extends SvModule {
  val WIDTH = SvParam(width, 8)
  val LANES = SvParam(lanes, 4)

  val clock = SvIO(Input(SvClock()))
  val reset = SvIO(Input(SvAsyncReset()))
  val io = SvIO(new SvBundle {
    val a   = Input(SvBits(WIDTH))
    val b   = Input(SvBits(WIDTH))
    val out = Output(SvBits(WIDTH + 4))
    val idx = Output(SvBits(LANES))
  })

  val packed_buf = SvReg(SvVec(LANES, SvBits(WIDTH)))

  val ALL_ONES = SvLocalParam(SvBits(WIDTH), SvFill1)
  val ONE      = SvLocalParam(SvBits(WIDTH), 1.svb)

  val lit_bin   = "b00".svb
  val lit_hex   = "hff".svb
  val lit_oct   = "o72".svb
  val lit_dec   = "d42".svb
  val lit_dec8  = 42.svb(8)
  val lit_unk   = "b1x0z".svb
  val lit_zero  = 0.svb(7)
  val zext_a    = SvZext(io.a, WIDTH + 4)
  val sext_b    = SvSext(io.b, WIDTH + 4)
  val signed_lt = SvSign(io.a) < SvSign(io.b)
  val parity    = io.a.xorR ^ io.b.andR

  val comb_out = SvWire(SvBits(WIDTH + 4))
  SvAlwaysComb {
    SvIf(signed_lt) {
      comb_out := zext_a + sext_b
    }.SvElse {
      comb_out := SvFill0
    }
  }
  io.out := comb_out

  SvFor(1, LANES, _ + 1, "gen_oh") { i =>
    val oh_out = SvBits(SvMux(i > 1, SvLog2Ceil(i), 1))
    val u_oh = SvModule(new SvOHToUInt(i)) { m =>
      m.io.in := io.a(i - 1, 0)
      oh_out  := m.io.out
    }
    io.idx(i) := oh_out(0)
  }
  io.idx(0) := parity

  SvIfNDef("SYNTHESIS") {
    SvInitial {
      packed_buf := SvFill0
    }
    SvAlwaysFF(clock.negative, reset) {
      SvIf(!reset) {
        SvAssert(io.a === ALL_ONES || !signed_lt, "unexpected condition")
        SvIf(parity) {
          SvDisplay("a=%h b=%h", io.a, io.b)
        }
        SvIf(io.a === 0.svb && io.b === ALL_ONES) {
          SvFatal(1, "illegal input combination")
        }
      }
    }
    SvInline("// custom inline sv comment or pragma")
  }
}

class SvMux1H(width: SvIntArg = 32, inputs: SvIntArg = 2) extends SvModule {
  val DATA_WIDTH = SvParam(width, 32)
  val INPUT_SIZE = SvParam(inputs, 2)
  val io = SvIO(new SvBundle {
    val sel = Input(SvBits(INPUT_SIZE))
    val in = Input(SvBits(INPUT_SIZE * DATA_WIDTH))
    val out = Output(SvBits(DATA_WIDTH))
  })
  val result = SvWire(SvBits(DATA_WIDTH))
  SvAlwaysComb {
    result := SvFill0
    SvFor(0, INPUT_SIZE) { i =>
      SvIf(io.sel(i)) {
        result := result | io.in.range(i * DATA_WIDTH, DATA_WIDTH)
      }
    }
  }
  io.out := result
}
