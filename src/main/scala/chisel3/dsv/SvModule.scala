// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.{Data, ExtModule, IntParam, IO, Param}
import chisel3.experimental.{SourceInfo, UnlocatableSourceInfo}
import chisel3.internal.firrtl.ir.Component
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import scala.collection.mutable.ArrayBuffer
import DsvContext._

/** A SystemVerilog definition that can also be instantiated as a Chisel ExtModule. */
abstract class SvModule(
  params: Map[String, Param] = Map.empty[String, Param],
  knownLayers: Seq[chisel3.layer.Layer] = Seq.empty[chisel3.layer.Layer],
  requirements: Seq[String] = Seq.empty[String]
) extends ExtModule(params, knownLayers, requirements) with SvDirections {
  private[dsv] val root = new SvBlock
  private[dsv] var block = root
  private[dsv] var mode: Mode = StatementMode
  private[dsv] val ports = ArrayBuffer.empty[SvLeaf]
  private[dsv] val parameters = ArrayBuffer.empty[SvParameter]
  private[dsv] val dependencies = ArrayBuffer.empty[SvModule]
  private[dsv] val headers = ArrayBuffer.empty[String]
  private[dsv] val inlineSources = ArrayBuffer.empty[(String, String)]
  private[dsv] var hasExternalSource = false
  private val portSeeds = ArrayBuffer.empty[(SvData, Data)]
  private var instance: Option[SvInstance] = None
  private var nextLabel = 0

  private class ActiveCase(val construct: String) {
    val branches = ArrayBuffer.empty[(Seq[SvExpr], SvBlock)]
    var default: Option[SvBlock] = None
  }
  private var activeCase: Option[ActiveCase] = None

  override private[chisel3] def _proposedName: String = identifier(modulePrefix + desiredName)
  private var resolvedDefName: Option[String] = None
  override protected[chisel3] def defName: String = resolvedDefName.getOrElse(_proposedName)

  private[dsv] def resolveSource(
    dedup:      ContentDedup,
    pending:    ContentDedup,
    isNameUsed: String => Boolean
  ): Option[SvSource] = {
    val baseName = resolvedDefName.getOrElse(defName)
    val canonical = SvRenderer.rawSource(this, Some("__dsv_dedup_placeholder__")).text
    val hash = MessageDigest.getInstance("SHA-256").digest(canonical.getBytes(UTF_8)).map(b => f"$b%02x").mkString
    val key = (baseName, hash)
    val entries = pending.get(key).orElse(dedup.get(key)).getOrElse(Vector.empty)
    entries.find(_._2 == canonical) match {
      case Some((name, _)) =>
        resolvedDefName = Some(name)
        require(defName == name, s"Conflicting SV definitions for $defName")
        None
      case None =>
        val name = Iterator.from(0).map(i => if (i == 0) baseName else s"${baseName}_$i")
          .find(n => !isNameUsed(n)).get
        resolvedDefName = Some(name)
        require(defName == name, s"Conflicting SV definitions for $defName")
        val source = SvRenderer.source(this, Some(name))
        pending(key) = entries :+ (name -> canonical)
        Some(source)
    }
  }

  protected final def Input[T <: Data](data: T)(implicit sourceInfo: SourceInfo): T = chisel3.Input(data)
  protected final def Output[T <: Data](data: T)(implicit sourceInfo: SourceInfo): T = chisel3.Output(data)
  protected final def Flipped[T <: Data](data: T)(implicit sourceInfo: SourceInfo): T = chisel3.Flipped(data)

  override def setInline(blackBoxName: String, blackBoxInline: String): Unit = {
    inlineSources += blackBoxName -> blackBoxInline
    hasExternalSource = true
    if (!DsvContext.standalone) super.setInline(blackBoxName, blackBoxInline)
  }

  override def addResource(blackBoxResource: String): Unit = {
    hasExternalSource = true
    if (!DsvContext.standalone) super.addResource(blackBoxResource)
  }

  override def addPath(blackBoxPath: String): Unit = {
    hasExternalSource = true
    if (!DsvContext.standalone) super.addPath(blackBoxPath)
  }

  private[dsv] def hasDsvContent: Boolean =
    ports.nonEmpty || parameters.nonEmpty || headers.nonEmpty || dependencies.nonEmpty || root.statements.nonEmpty

  private[dsv] def validateSourceMode(): Unit =
    require(!(hasDsvContent && hasExternalSource), s"$defName cannot mix DSV content with setInline, addResource, or addPath")

  private[dsv] def validateParams(): Unit =
    parameters.foreach(p => require(!super._params.contains(p.name), s"Duplicate parameter ${p.name} on $defName"))

  private[dsv] def procedural: Boolean = mode.isInstanceOf[AlwaysMode]
  private[dsv] def requireConcurrent(what: String): Unit =
    require(mode == StatementMode && instance.isEmpty, s"$what requires a concurrent statement block")

  private[dsv] def inMode[T](next: Mode)(body: => T): T = {
    val previous = mode
    mode = next
    try body
    finally mode = previous
  }

  private[dsv] def capture(body: => Unit): SvBlock = {
    val previous = block
    val child = new SvBlock
    block = child
    try body
    finally block = previous
    child
  }

  private def captureCase(next: Option[ActiveCase])(body: => Unit): SvBlock = {
    val previous = activeCase
    activeCase = next
    try capture(body)
    finally activeCase = previous
  }

  private[dsv] def caseStatement(construct: String, keyword: String, sel: SvExpr, prefix: String)(body: => Unit): Unit = {
    require(procedural, s"$construct requires a procedural block")
    val current = new ActiveCase(construct)
    val scratch = captureCase(Some(current))(body)
    require(scratch.statements.isEmpty, s"$construct body may only contain SvIs/SvDefault branches")
    require(current.branches.nonEmpty || current.default.nonEmpty, s"$construct requires at least one branch")
    block.statements += SvStmt.Case(keyword, sel, prefix, current.branches.toVector, current.default)
  }

  private def currentCase: ActiveCase =
    activeCase.getOrElse(throw new IllegalArgumentException("SvIs/SvDefault requires an enclosing SvCaseZ body or SvCase body"))

  private[dsv] def caseBranch(conds: Seq[SvExpr])(body: => Unit): Unit = {
    val current = currentCase
    require(current.default.isEmpty, s"SvIs cannot follow SvDefault in ${current.construct}")
    current.branches += ((conds, captureCase(None)(body)))
  }

  private[dsv] def caseDefault(body: => Unit): Unit = {
    val current = currentCase
    require(current.default.isEmpty, s"Duplicate SvDefault in ${current.construct}")
    current.default = Some(captureCase(None)(body))
  }

  private[dsv] def label(kind: String, name: String): String = {
    if (name.nonEmpty) identifier(name)
    else {
      val generated = s"gen_${kind}_$nextLabel"
      nextLabel += 1
      generated
    }
  }

  private var loopVars = List.empty[SvLoopVar]

  private[dsv] def loop(begin: SvIntExpr, end: SvIntExpr, step: SvIntExpr => SvIntExpr, name: String)(
    body: SvLoopVar => Unit
  ): Unit = {
    import SvExpr.Binary
    val previous = loopVars
    val names = Iterator("i", "j", "k", "l", "m", "n") ++ Iterator.from(0).map(i => s"i$i")
    val loop = new SvLoopVar(names.find(n => !previous.exists(_.name == n)).get)
    def append(loop: SvLoopVar, next: SvIntExpr): Unit = {
      val descending = next.form match {
        case Binary("-", _, rhs: SvIntExpr) => !rhs.constant.exists(_ < 0)
        case Binary("+", lhs: SvIntExpr, rhs: SvIntExpr) => (if (lhs eq loop) rhs else lhs).constant.exists(_ < 0)
        case Binary("/" | ">>", _, _) => true
        case _ => false
      }
      val label = if (procedural) None else Some(this.label("for", name))
      loopVars = loop :: previous
      val statements = try capture(body(loop))
      finally loopVars = previous
      require(!previous.exists(_.name == loop.name), s"Duplicate active SV loop variable ${loop.name}")
      block.statements += SvStmt.Loop(loop, begin, end, next, if (descending) ">" else "<", statements, label)
    }
    append(loop, step(loop))
  }

  private[dsv] def addParam(param: SvParameter): Unit = {
    requireConcurrent("parameter")
    require(block eq root, "parameter requires module scope")
    parameters += param
  }

  private[dsv] def declare[T <: SvLeaf](signal: T, kind: String): T = {
    mode match {
      case StatementMode =>
        require(instance.isEmpty, "Cannot declare signals in an instance connection block")
        require(signal.scope.isEmpty && signal.port.isEmpty, "DSV signal is already declared")
        signal.scope = Some(block)
        signal.kind = kind
        block.statements += SvStmt.Decl(signal)
      case TypeCapture | PortCapture => ()
      case _: AlwaysMode => throw new IllegalArgumentException("Cannot declare a signal inside a procedural block")
    }
    signal
  }

  private[dsv] def io[T <: SvData](gen: => T, flat: Boolean): T = {
    requireConcurrent("SV IO")
    require(block eq root, "SV IO requires module scope")
    val data = inMode(PortCapture)(gen)
    def visit(node: SvData, parts: List[String], flip: Boolean, forced: Option[Boolean]): Unit = {
      val inverted = flip ^ node.flipped
      val direction = forced.orElse(node.direction.map(_ ^ inverted))
      node match {
        case b: SvBundle =>
          b.fields.foreach { case (name, field) => visit(field, parts :+ name, inverted, direction) }
        case leaf: SvLeaf =>
          require(leaf.port.isEmpty && leaf.scope.isEmpty, "DSV port is already declared")
          val portName = () => {
            val prefix = if (flat && parts.nonEmpty) Nil else List(data.seedOpt.getOrElse("io"))
            identifier((prefix ++ parts).mkString("_"))
          }
          leaf.port = Some(direction.getOrElse(inverted) -> portName)
          ports += leaf
        case other =>
          throw new IllegalArgumentException(s"Unsupported SV IO type: ${other.getClass.getSimpleName}")
      }
    }
    val firstPort = ports.size
    visit(data, Nil, flip = false, None)
    if (!DsvContext.standalone) {
      implicit val info: UnlocatableSourceInfo.type = UnlocatableSourceInfo
      val tpe = SvBundle.directed(data.chiselType, data).asInstanceOf[data.ChiselType]
      // An empty bundle binds as a view of zero ports in either IO mode.
      val flatten = flat || ports.size == firstPort
      val bound = if (flatten) chisel3.FlatIO(tpe) else IO(tpe)
      data.bind(bound)
      if (!flatten || !data.isInstanceOf[SvBundle]) portSeeds += data -> bound
    }
    data
  }

  private def validateTarget(lhs: SvExpr): Unit = {
    val leaves = lhs.lvalues.getOrElse(throw new IllegalArgumentException("Assignment target must be an SV lvalue"))
    leaves.foreach { leaf =>
      require(leaf._parent.contains(this) && (leaf.port.nonEmpty || leaf.scope.nonEmpty), "Assignment target belongs to another scope")
      require(!leaf.port.exists(_._1), "Cannot assign to an Input port")
      val allowed = (leaf.kind, mode) match {
        case ("wire", StatementMode) => true
        case ("comb", AlwaysMode("always_comb")) => true
        case ("latch", AlwaysMode("always_latch")) => true
        case ("reg", AlwaysMode("always_ff" | "initial")) => true
        case _ => false
      }
      require(allowed, s"Cannot assign to ${leaf.kind} in $mode")
    }
  }

  private[dsv] def assign(lhs: SvExpr, rhs: SvExpr): Unit = instance match {
    case Some(inst) =>
      def childPort(expr: SvExpr): Option[SvLeaf] = expr match {
        case leaf: SvLeaf if inst.module.ports.contains(leaf) => Some(leaf)
        case _ => None
      }
      val (port, connection) = (childPort(lhs), childPort(rhs)) match {
        case (Some(input), None) if input.port.get._1 => input -> rhs
        case (None, Some(output)) if !output.port.get._1 =>
          validateTarget(lhs)
          output -> lhs
        case _ => throw new IllegalArgumentException("Connect a child Input from an expression or a child Output to an lvalue")
      }
      require(!inst.connections.contains(port), s"Port ${port.name} is already connected")
      inst.connections(port) = connection
    case None =>
      validateTarget(lhs)
      val operator = mode match {
        case StatementMode => "assign"
        case AlwaysMode("always_ff") => "<="
        case _ => "="
      }
      block.statements += SvStmt.Assign(lhs, rhs, operator)
  }

  private[dsv] def instantiate[T <: SvModule](gen: => T)(connect: T => Unit): SvInstance = {
    requireConcurrent("SV instance")
    val ancestors = Iterator.iterate(Option(this): Option[SvModule])(_.flatMap(_._parent.collect { case m: SvModule => m }))
      .takeWhile(_.nonEmpty).flatten.map(_.defName).toVector.reverse
    require(ancestors.distinct == ancestors, s"Cyclic SV dependency: ${ancestors.mkString(" -> ")}")
    val child = DsvContext.construct(gen)
    require(!ancestors.contains(child.defName), s"Cyclic SV dependency: ${(ancestors :+ child.defName).mkString(" -> ")}")
    val stmt = new SvInstance(child, block)
    instance = Some(stmt)
    try connect(child)
    finally instance = None
    val missing = child.ports.filter(p => p.port.get._1 && !stmt.connections.contains(p))
    require(missing.isEmpty, s"Unconnected Input ports on ${child.defName}: ${missing.map(_.name).mkString(", ")}")
    dependencies += child
    block.statements += stmt
    stmt
  }

  override protected def _params: Map[String, Param] = {
    validateParams()
    super._params ++ parameters.iterator.map { p =>
      p.name -> IntParam(p.concrete.getOrElse(throw new IllegalArgumentException(s"Symbolic parameter ${p.name} at Chisel boundary")))
    }
  }

  override private[chisel3] def generateComponent(): Option[Component] = {
    portSeeds.foreach { case (sv, data) => data.suggestName(sv.seedOpt.getOrElse("io")) }
    val component = super.generateComponent()
    validateSourceMode()
    if (hasDsvContent) {
      val emitted = DsvContext.sources
      val closure = SvExporter.collect(Seq(this), emitted, DsvContext.contentDedup)
      val (ownSources, childSources) = closure.partition(_.moduleName == defName)
      (ownSources ++ childSources).foreach { src =>
        if (!emitted.contains(src.moduleName)) {
          super.setInline(src.fileName, src.text.stripSuffix("\n") + "\n\n")
          emitted(src.moduleName) = src
        }
      }
    }
    component
  }
}

object SvModule {
  def apply[T <: SvModule](gen: => T)(connect: T => Unit): SvInstance = DsvContext.module.instantiate(gen)(connect)
}
