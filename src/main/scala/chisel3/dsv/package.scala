// SPDX-License-Identifier: Apache-2.0

package chisel3

import scala.language.implicitConversions

package object dsv {
  import DsvContext._
  import SvExpr._

  implicit def svInt(value: Int): SvIntExpr = SvIntExpr.literal(value)
  implicit def svBigInt(value: BigInt): SvIntExpr = SvIntExpr.literal(value)
  implicit def svBoolean(value: Boolean): SvBoolExpr = SvBoolExpr.literal(value)

  implicit final class SvStringLiteral(private val value: String) extends AnyVal {
    def svb: SvExpr = based(value)

    /** Inline an SV expression, e.g. `"gen_lane[0].u_fifo.valid".expr`. Raw names bypass port inference. */
    def expr: SvExpr = {
      val text = value.trim
      require(text.nonEmpty && !text.exists(";\r\n".contains(_)), "Expected a single SV expression")
      val reference = text.matches("""[A-Za-z_$][\w$]*(?:\[[^\]]+\]|\.[A-Za-z_$][\w$]*)*""")
      new SvExpr(Atom(() => if (reference) text else s"($text)"), None)
    }
  }
  implicit final class SvIntLiteral(private val value: Int) extends AnyVal {
    def svb: SvExpr = {
      require(value >= 0, "SV literal must be unsigned")
      literal(value.toString, None)
    }
    def svb(width: SvIntExpr): SvExpr = sized(value, width)
  }
  implicit final class SvBigIntLiteral(private val value: BigInt) extends AnyVal {
    def svb: SvExpr = {
      require(value >= 0, "SV literal must be unsigned")
      literal(value.toString, None)
    }
    def svb(width: SvIntExpr): SvExpr = sized(value, width)
  }
  implicit final class SvBooleanLiteral(private val value: Boolean) extends AnyVal {
    def svb: SvBoolExpr = svBoolean(value)
  }

  def SvFill0: SvExpr = literal("'0", None, Some(BigInt(0)))
  def SvFill1: SvExpr = literal("'1", None)
  def SvDontCare: SvExpr = literal("'x", None)
  def SvDontCare(width: SvIntExpr): SvExpr = dontCare(width)

  def SvInput[T <: SvData](data: T): T = { data.direction = Some(true); data.flipped = false; data }
  def SvOutput[T <: SvData](data: T): T = { data.direction = Some(false); data.flipped = false; data }
  def SvFlipped[T <: SvData](data: T): T = { data.flipped = !data.flipped; data }
  def SvIO[T <: SvData](gen: => T): T = module.io(gen, flat = false)
  def SvFlatIO[T <: SvData](gen: => T): T = module.io(gen, flat = true)

  def SvBits(width: SvIntExpr): SvBits = module.declare(new SvBits(width), "wire")
  def SvBool(): SvBool = module.declare(new SvBool, "wire")
  def SvClock(): SvClock = module.declare(new SvClock, "wire")
  def SvAsyncReset(): SvAsyncReset = module.declare(new SvAsyncReset, "wire")
  def SvVec[T <: SvElement](n: SvIntExpr, gen: => T): SvVec[T] =
    module.declare(new SvVec(n, module.inMode(TypeCapture)(gen)), "wire")
  def SvVec[T <: SvBundle](n: SvIntExpr, gen: => T)(implicit dummy: DummyImplicit): SvBundleVec[T] =
    module.declare(new SvBundleVec(n, gen), "wire")
  def SvMem[T <: SvElement](n: SvIntExpr, gen: => T): SvMem[T] =
    module.declare(new SvMem(n, module.inMode(TypeCapture)(gen)), "wire")
  def SvMem[T <: SvBundle](n: SvIntExpr, gen: => T)(implicit dummy: DummyImplicit): SvBundleMem[T] =
    module.declare(new SvBundleMem(n, gen), "wire")
  def SvDecoupled[T <: SvData](gen: => T): SvDecoupled[T] = new SvDecoupled(gen)

  private def logic[T <: SvDeclarable](kind: String, gen: => T): T = module.declare(module.inMode(TypeCapture)(gen), kind)
  def SvWire[T <: SvDeclarable](gen: => T): T = logic("comb", gen)
  def SvLatch[T <: SvLeaf](gen: => T): T = logic("latch", gen)
  def SvReg[T <: SvDeclarable](gen: => T): T = logic("reg", gen)

  def SvParam(arg: SvIntExpr, default: SvIntExpr): SvIntParam = SvParameters.integer(arg, default)
  def SvParam(arg: SvBoolExpr, default: SvBoolExpr): SvBoolParam = SvParameters.bool(arg, default)
  def SvParam(width: SvIntExpr, arg: SvBitsParam, default: SvBitsParam): SvBitsParam = {
    val sizedDefault = default.unsizedBigInt.fold(SvBitsParam(width, default: SvExpr))(SvBitsParam(width, _))
    SvParameters.bits(arg, sizedDefault)
  }
  def SvLocalParam(init: SvIntExpr): SvIntExpr = SvParameters.localInt(init)
  def SvLocalParam(gen: => SvPacked, init: SvExpr): SvExpr = SvParameters.localPacked(gen, init)

  def SvLog2Ceil(arg: SvIntExpr): SvIntExpr = {
    def log(n: BigInt): BigInt = if (n <= 1) BigInt(0) else BigInt((n - 1).bitLength)
    arg.constant.fold(new SvIntExpr(Call("$clog2", arg), () => arg.value.map(log), None))(n => SvIntExpr.literal(log(n)))
  }
  def SvMux(cond: SvBoolExpr, yes: SvIntExpr, no: SvIntExpr): SvIntExpr =
    new SvIntExpr(Mux(cond, yes, no), () => cond.value.flatMap(b => if (b) yes.value else no.value), None)
  def SvMux(cond: SvExpr, yes: SvExpr, no: SvExpr): SvExpr = {
    requireActiveModule()
    new SvExpr(Mux(cond, yes, no), yes.widthExpr.orElse(no.widthExpr)) {
      override private[dsv] def integerResult = yes.integerResult && no.integerResult
      override private[dsv] def signedResult = yes.signedResult && no.signedResult
    }
  }
  def SvCat(xs: SvExpr*): SvExpr = {
    requireActiveModule()
    concat(xs.toVector)
  }
  def SvRepl(n: SvIntExpr, x: SvExpr): SvExpr = {
    requireActiveModule()
    new SvExpr(Repeat(n, x), x.widthExpr.map(n * _))
  }
  def SvSign(x: SvExpr): SvExpr = {
    requireActiveModule()
    new SvExpr(Call("$signed", x), x.widthExpr)
  }
  /** True if any bit of x is X or Z. */
  def SvIsUnknown(x: SvExpr): SvExpr = {
    requireActiveModule()
    new SvExpr(Call("$isunknown", x), oneBit)
  }
  /** True if all bits are known and exactly one bit is set. */
  def SvOnehotChk(x: SvExpr): SvExpr = !SvIsUnknown(x) && new SvExpr(Call("$onehot", x), oneBit)
  /** True if all bits are known and at most one bit is set. */
  def SvOnehot0Chk(x: SvExpr): SvExpr = !SvIsUnknown(x) && new SvExpr(Call("$onehot0", x), oneBit)
  def SvZext(x: SvExpr, width: SvIntExpr): SvExpr = {
    requireActiveModule()
    new SvExpr(Cast(width, x), Some(width))
  }
  def SvSext(x: SvExpr, width: SvIntExpr): SvExpr = SvZext(SvSign(x), width)

  def SvIf(cond: SvExpr, label: String = "")(body: => Unit): SvIf = new SvIf(module, cond, label)(body)
  def SvIfDef(name: String)(body: => Unit): SvIfDef = new SvIfDef(module, defined = true, name)(body)
  def SvIfNDef(name: String)(body: => Unit): SvIfDef = new SvIfDef(module, defined = false, name)(body)
  def SvIs(cond: SvExpr, more: SvExpr*)(body: => Unit): Unit = module.caseBranch(cond +: more)(body)
  def SvDefault(body: => Unit): Unit = module.caseDefault(body)

  def SvFor(begin: SvIntExpr, end: SvIntExpr, step: SvIntExpr => SvIntExpr = x => x + 1, name: String = "")(
    body: SvLoopVar => Unit
  ): Unit = module.loop(begin, end, step, name)(body)

  private def process(kind: String, edges: Seq[SvEdge] = Seq.empty)(body: => Unit): Unit = {
    val owner = module
    owner.requireConcurrent(kind)
    val block = owner.inMode(AlwaysMode(kind))(owner.capture(body))
    owner.block.statements += SvStmt.Process(kind, edges, block)
  }
  def SvAlways(clock: SvSensitivity, more: SvSensitivity*)(body: => Unit): Unit =
    process("always", (clock +: more).map(_.edge).toVector)(body)
  def SvAlwaysFF(clock: SvSensitivity, resets: SvSensitivity*)(body: => Unit): Unit =
    process("always_ff", (clock +: resets).map(_.edge).toVector)(body)
  def SvAlwaysComb(body: => Unit): Unit = process("always_comb")(body)
  def SvAlwaysLatch(body: => Unit): Unit = process("always_latch")(body)
  def SvInitial(body: => Unit): Unit = process("initial")(body)

  def SvFileHeader(text: String): Unit = {
    module.requireConcurrent("SV file header")
    require(module.block eq module.root, "SV file header requires module scope")
    module.headers += text
  }
  /** Preserve a blank line from the Scala DSV source in the rendered SystemVerilog. */
  def SvNewLine(): Unit = DsvContext.current.foreach { module =>
    module.mode match {
      case TypeCapture | PortCapture => ()
      case _ =>
        val statements = module.block.statements
        if (statements.lastOption.exists(_ != SvStmt.NewLine)) statements += SvStmt.NewLine
    }
  }

  def SvInline(text: String): Unit = {
    module.requireDesign("SvInline")
    module.block.statements += SvStmt.Inline(text)
  }
  private def debug(stmt: SvStmt): Unit = {
    require(module.procedural, "SV debug statement requires a procedural block")
    module.block.statements += stmt
  }
  def SvAssert(cond: SvExpr, message: String, args: SvExpr*): Unit =
    debug(SvStmt.Assert(cond, message, args.toVector))
  def SvPrintf(message: String, args: SvExpr*): Unit = debug(SvStmt.Debug("write", None, message, args.toVector))
  def SvDisplay(message: String, args: SvExpr*): Unit = debug(SvStmt.Debug("display", None, message, args.toVector))
  def SvFatal(code: Int, message: String, args: SvExpr*): Unit = debug(SvStmt.Debug("fatal", Some(code), message, args.toVector))
}
