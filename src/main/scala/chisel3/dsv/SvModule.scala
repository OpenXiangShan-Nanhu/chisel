// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.{Data, ExtModule, IntParam, IO, Param}
import chisel3.experimental.{SourceInfo, UnlocatableSourceInfo}
import chisel3.internal.firrtl.ir.Component
import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import scala.collection.mutable.{ArrayBuffer, LinkedHashMap}
import DsvContext._

/** A SystemVerilog definition that can also be instantiated as a Chisel ExtModule. */
abstract class SvModule(
  params: Map[String, Param] = Map.empty[String, Param],
  knownLayers: Seq[chisel3.layer.Layer] = Seq.empty[chisel3.layer.Layer],
  requirements: Seq[String] = Seq.empty[String]
) extends ExtModule(params, knownLayers, requirements) with SvDirections {
  // Port names settle after construction and must stay visible in generated blocks.
  private lazy val portNames = ports.iterator.map(_.name).toSet
  private[dsv] val root = new SvBlock(portNames)
  private[dsv] var block = root
  private[dsv] var mode: Mode = StatementMode
  private[dsv] val ports = ArrayBuffer.empty[SvLeaf]
  private[dsv] val parameters = ArrayBuffer.empty[SvParameter]
  private val instances = LinkedHashMap.empty[SvModule, SvInstance]
  private[dsv] def dependencies = instances.keys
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

  override def desiredName: String = {
    val base = if (this.isInstanceOf[SvContract]) getClass.getSuperclass.getSimpleName else super.desiredName
    if (this.isInstanceOf[SvExport]) base.stripSuffix("Impl") else base
  }

  override private[chisel3] def _proposedName: String = identifier(modulePrefix + desiredName)
  private var resolvedDefName: Option[String] = None
  override protected[chisel3] def defName: String = resolvedDefName.getOrElse(_proposedName)

  private[dsv] def resolveSource(
    dedup:      ContentDedup,
    pending:    ContentDedup,
    isNameUsed: String => Boolean,
    contracts:  Seq[SvIndexEntry]
  )(render: => SvSource): Option[SvSource] = {
    // A later sibling may supply an input (e.g. ready) of an earlier instance.
    instances.foreach { case (child, inst) =>
      val missing = child.ports.filter(p => p.port.get._1 && !inst.connections.contains(p))
      require(missing.isEmpty, s"Unconnected Input ports on ${child.defName}: ${missing.map(_.name).mkString(", ")}")
    }
    val baseName = resolvedDefName.getOrElse(defName)
    val canonical = SvRenderer.rawSource(this, Some("__dsv_dedup_placeholder__")).text
    val hash = MessageDigest.getInstance("SHA-256").digest(canonical.getBytes(UTF_8)).map(b => f"$b%02x").mkString
    val key = (baseName, hash, contracts.map(_.factoryClass))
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
        val source = render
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

  private[dsv] var sampling = Option.empty[(SvClock, Option[SvExpr])]
  private var contractScope = Option.empty[SvBlock]

  private[dsv] final def beginContract(): SvBlock = {
    require(block.eq(root) && contractScope.isEmpty && DsvContext.standalone,
      "SvContract requires a standalone DSV definition")
    // Resolve design names in normal declaration order before a contract can refer to them.
    SvRenderer.rawSource(this)
    val reserved = portNames ++ root.declaredNames
    val scope = new SvBlock(reserved, Some(root))
    contractScope = Some(scope)
    block = scope
    scope
  }

  private[dsv] def requireContract(what: String): Unit =
    require(contractScope.exists(block.sees), s"$what requires an active SvContract")

  private[dsv] def requireDesign(what: String): Unit =
    require(contractScope.isEmpty, s"$what is not allowed inside SvContract")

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
    val child = new SvBlock(portNames, Some(previous))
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

  private[dsv] def declare[T <: SvDeclarable](data: T, kind: String): T = {
    mode match {
      case StatementMode =>
        require(instance.isEmpty, "Cannot declare signals in an instance connection block")
        val signals = data.declarations
        require(signals.nonEmpty, "SvWire/SvReg requires at least one payload field")
        signals.foreach { signal =>
          require(signal.unbound, "DSV signal is already declared")
          signal.scope = Some(block)
          signal.kind = kind
          block.statements += SvStmt.Decl(signal)
        }
        // A name suggested inside the generator preceded the leaf declarations.
        data match {
          case bundle: SvBundle => bundle.seedOpt.foreach(bundle.prefixLeaves)
          case _ =>
        }
      case TypeCapture | PortCapture => ()
      case _: AlwaysMode => throw new IllegalArgumentException("Cannot declare a signal inside a procedural block")
    }
    data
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
          require(b.portOwner.isEmpty, "DSV port is already declared")
          b.portOwner = Some(this)
          b.fields.foreach { case (name, field) => visit(field, parts :+ name, inverted, direction) }
        case leaf: SvLeaf =>
          require(leaf.unbound, "DSV port is already declared")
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
      contractScope.foreach { scope =>
        require(leaf.scope.exists(_.sees(scope)), "SvContract cannot drive a DUT signal")
      }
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

  private[dsv] def assign(lhs: SvExpr, rhs: SvExpr): Unit = assign(lhs, rhs, instance)

  private def validateOutputIndices(target: SvExpr): Unit = {
    import SvExpr._
    // Instances require concurrent scope, so only active generate loops can supply indices.
    // Both integer and genvar loop variables extend SvIntExpr, including in arithmetic.
    def inScope(expr: SvExpr): Boolean = expr match {
      case loop: SvLoopVar => loopVars.contains(loop)
      case _ => expr.form match {
        case Binary(_, x, y) => inScope(x) && inScope(y)
        case Unary(_, x) => inScope(x)
        case Call(_, x, _) => inScope(x)
        case Mux(c, x, y) => inScope(c) && inScope(x) && inScope(y)
        case _ => true
      }
    }
    target.form match {
      case Select(base, index, span) =>
        require(index.isInstanceOf[SvIntExpr] && inScope(index) && span.forall(x => inScope(x._2)),
          "Child output connection requires a constant or genvar index")
        validateOutputIndices(base)
      case Cat(args, _) => args.foreach(validateOutputIndices)
      case _ =>
    }
  }

  private def assign(lhs: SvExpr, rhs: SvExpr, target: Option[SvInstance]): Unit = target match {
    case Some(inst) =>
      def childPort(expr: SvExpr): Option[SvLeaf] = expr match {
        case leaf: SvLeaf if inst.module.ports.contains(leaf) => Some(leaf)
        case leaf: SvBits => leaf.view.collect {
          case a: SvArray if inst.module.ports.contains(a) => a
        }
        case _ => None
      }
      val (port, connection) = (childPort(lhs), childPort(rhs)) match {
        case (Some(input), None) if input.port.get._1 => input -> rhs
        case (None, Some(output)) if !output.port.get._1 =>
          validateTarget(lhs)
          validateOutputIndices(lhs)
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

  private[dsv] def bulkConnect(left: SvBundle, right: SvBundle): Unit = {
    require(mode == StatementMode, "SvBundle <> requires a concurrent statement block")
    def child(bundle: SvBundle): Option[SvInstance] = bundle.portOwner.filterNot(_ eq this).map { owner =>
      instances.get(owner).filter(_.scope eq block).getOrElse(
        throw new IllegalArgumentException("SvBundle <> port belongs to another scope"))
    }
    val a = child(left)
    val b = child(right)
    require(instance.forall(i => a.contains(i) || b.contains(i)), "SvBundle <> must connect the active child")

    // A module input drives the parent body, whereas an instance input is a sink.
    def portOf(leaf: SvLeaf, bundle: SvBundle): SvLeaf = {
      val port = leaf.lvalues.get.head
      require(port.port.nonEmpty && port._parent == bundle.portOwner,
        "SvBundle <> requires bound IO ports in the expected scope")
      port
    }

    // Local nets take their direction from the bound endpoint, independent of
    // operand order and of any direction annotations on the local template.
    if (left.portOwner.isEmpty || right.portOwner.isEmpty) {
      val (io, local, inst) = if (left.portOwner.isDefined) (left, right, a) else (right, left, b)
      require(io.portOwner.nonEmpty, "SvBundle <> requires bound SvIO or SvFlatIO on at least one side")
      val leaves = SvBundle.matchingLeaves(io, local)
      require(leaves.nonEmpty, "SvBundle <> requires a nonempty local bundle")
      leaves.foreach { case (pin, net) =>
        val port = portOf(pin, io)
        val wire = net.lvalues.get.head
        require(wire._parent.contains(this) && wire.scope.exists(block.sees) && wire.port.isEmpty,
          "SvBundle <> requires a local wire in the current scope")
        require(wire.kind == "wire", "SvBundle <> requires local wires, not procedural signals")
        require(net.widthExpr.nonEmpty, "SvBundle <> requires a packed wire or an indexed SvMem")
        val pinIsSink = port.port.get._1 == inst.isDefined
        if (pinIsSink) assign(pin, net, inst)
        else assign(net, pin, inst)
      }
      return
    }

    val pairs = SvBundle.matchingLeaves(left, right).map { case (x, y) =>
      val px = portOf(x, left)
      val py = portOf(y, right)
      val sink = px.port.get._1 != left.portOwner.contains(this)
      val otherSink = py.port.get._1 != right.portOwner.contains(this)
      require(sink != otherSink,
        s"SvBundle <> conflicting directions: ${px.name} and ${py.name} are both ${if (sink) "sinks" else "drivers"}")
      if (sink) (x, y, a, b) else (y, x, b, a)
    }
    pairs.foreach {
      case (sink, source, Some(in), Some(out)) =>
        val wire = instanceWire(source, in, out)
        assign(wire, source, Some(out))
        assign(sink, wire, Some(in))
      case (sink, source, _, _) => assign(sink, source, a.orElse(b))
    }
  }

  private def instanceWire(source: SvLeaf, in: SvInstance, out: SvInstance): SvLeaf = {
    val wire = source match {
      case _: SvBits | _: SvArray => new SvBits(out.portWidth(source.widthExpr.get))
      case _ => new SvBool
    }
    wire.suggestName(s"dsv_${source.name}")
    wire.scope = Some(block)
    // Declare the shared net before either use, including already emitted instances.
    val first = block.statements.indexWhere(s => (s eq in) || (s eq out))
    if (first < 0) block.statements += SvStmt.Decl(wire)
    else block.statements.insert(first, SvStmt.Decl(wire))
    wire
  }

  private[dsv] def instantiate[T <: SvModule](gen: => T)(connect: T => Unit): SvInstance = {
    requireDesign("SV instance")
    requireConcurrent("SV instance")
    val ancestors = Iterator.iterate(Option(this): Option[SvModule])(_.flatMap(_._parent.collect { case m: SvModule => m }))
      .takeWhile(_.nonEmpty).flatten.map(_.defName).toVector.reverse
    require(ancestors.distinct == ancestors, s"Cyclic SV dependency: ${ancestors.mkString(" -> ")}")
    val child = DsvContext.construct(gen)
    require(!child.isInstanceOf[SvContract], "Contracts cannot be hardware instances")
    require(!ancestors.contains(child.defName), s"Cyclic SV dependency: ${(ancestors :+ child.defName).mkString(" -> ")}")
    val stmt = new SvInstance(child, block)
    instances(child) = stmt
    instance = Some(stmt)
    try connect(child)
    finally instance = None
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
    if (hasDsvContent || this.isInstanceOf[SvExtModule]) {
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
