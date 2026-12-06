// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.{Bool, Clock, Data, Record, UInt, Width}
import scala.collection.immutable.SeqMap
import SvExpr.Atom

/** Base of SV port types, including arrays flattened to one vector per leaf. Call `.chisel` on a bound IO. */
sealed trait SvData extends SvExpr {
  type ChiselType <: Data
  private[dsv] var direction: Option[Boolean] = None
  private[dsv] var flipped = false
  private var bound: Option[ChiselType] = None
  private[dsv] def chiselType: ChiselType
  private[dsv] def bind(data: Data): Unit = bound = Some(data.asInstanceOf[ChiselType])
  final def chisel: ChiselType = {
    require(DsvContext.current.isEmpty, "Cannot access Chisel handle inside an SvModule")
    bound.getOrElse(throw new IllegalArgumentException("DSV value is not a Chisel IO"))
  }

  /** View the payload as one assignable vector in an active SvModule.
    * Array index zero occupies the low bits. Bundles put the first field at the MSB.
    */
  def asSvBits: SvExpr = {
    SvExpr.requireActiveModule()
    this
  }

  def :=(rhs: ChiselType)(implicit sourceInfo: chisel3.experimental.SourceInfo): Unit = chisel := rhs
}

object SvData {
  import scala.language.implicitConversions

  implicit def svArrayToUInt(sv: SvArray): UInt = sv.chisel
  implicit def svBitsToUInt(sv: SvBits): UInt = sv.chisel
  implicit def svBoolToBool(sv: SvBool): Bool = sv.chisel
  implicit def svClockToClock(sv: SvClock): Clock = sv.chisel
  implicit def svAsyncResetToAsyncReset(sv: SvAsyncReset): chisel3.AsyncReset = sv.chisel
}

/** A local value that can be declared with SvWire or SvReg. */
sealed trait SvDeclarable extends SvNamed {
  private[dsv] def declarations: Seq[SvLeaf]
}

private[dsv] sealed trait SvAggregate extends SvDeclarable {
  private[dsv] def prefixLeaves(prefix: String): Unit

  private[chisel3] override def forceAutoSeed(seed: String): this.type = {
    if (!SvExpr.syntheticSeed(seed)) {
      super.forceAutoSeed(seed)
      seedOpt.foreach(prefixLeaves)
    }
    this
  }

  override def suggestName(seed: => String): this.type = {
    super.suggestName(seed)
    seedOpt.filterNot(SvExpr.syntheticSeed).foreach(prefixLeaves)
    this
  }
}

/** A scalar or array leaf. Array constructors reject clocks and resets. */
sealed abstract class SvElement private[dsv] (width: Option[SvIntExpr]) extends SvLeaf(width) with SvData {
  private[dsv] def totalWidth: SvIntExpr = widthExpr.get
  override private[dsv] def shape = Some(this)
}

/** A legal packed-array element. */
sealed abstract class SvPacked private[dsv] (width: SvIntExpr) extends SvElement(Some(width))

abstract class SvLeaf private[dsv] (width: Option[SvIntExpr]) extends SvExpr(null, width) with SvDeclarable {
  private[dsv] def declarations = Seq(this)
  private[dsv] var kind = "wire"
  private[dsv] var port: Option[(Boolean, () => String)] = None
  private[dsv] var scope: Option[SvBlock] = None
  private[dsv] var view: Option[SvExpr] = None
  private[dsv] def unbound: Boolean = port.isEmpty && scope.isEmpty && view.isEmpty
  private[dsv] var attributes = Vector.empty[(String, String)]
  private[dsv] def packed: Seq[SvIntExpr] = Seq.empty
  private[dsv] def unpacked: Seq[SvIntExpr] = Seq.empty
  private[dsv] def flattened: Boolean = false
  override private[dsv] def flatIndex: Option[SvExpr.FlatIndex] = view.flatMap(_.flatIndex)
  private[dsv] def name: String = port.map(_._2()).orElse(scope.map(_.name(this, "signal"))).getOrElse {
    throw new IllegalArgumentException("Unbound DSV signal")
  }
  override private[dsv] def autoWire = false
  override private[dsv] def form: SvExpr.Node = view.fold[SvExpr.Node](Atom(() => {
    if (port.nonEmpty) SvRenderer.recordPort(this)
    name
  }))(_.form)
  override private[dsv] def lvalues: Option[Seq[SvLeaf]] = view match {
    case Some(selected) => selected.lvalues
    case None => Some(Seq(this))
  }

  def attr(key: String, value: String): this.type = {
    attributes :+= DsvContext.identifier(key) -> value
    this
  }
}

final class SvBits private[dsv] (width: SvIntExpr) extends SvPacked(width) {
  type ChiselType = UInt
  private[dsv] def chiselType = UInt(Width(width.size))
  override private[dsv] def packed = Seq(width)
}
final class SvBool private[dsv] () extends SvPacked(SvIntExpr.literal(1)) {
  type ChiselType = Bool
  private[dsv] def chiselType = Bool()
}

sealed trait SvSensitivity {
  private[dsv] def edge: SvEdge
}
final class SvEdge private[dsv] (private[dsv] val signal: SvExpr, private[dsv] val negative: Boolean)
    extends SvSensitivity {
  private[dsv] def edge = this
}
sealed abstract class SvEdgeSignal private[dsv] () extends SvElement(SvExpr.oneBit) with SvSensitivity {
  private[dsv] def edge = new SvEdge(this, negative = false)
  def negative: SvEdge = new SvEdge(this, negative = true)
}
final class SvClock private[dsv] () extends SvEdgeSignal {
  type ChiselType = Clock
  private[dsv] def chiselType = Clock()
}
final class SvAsyncReset private[dsv] () extends SvEdgeSignal {
  type ChiselType = chisel3.AsyncReset
  private[dsv] def chiselType = chisel3.AsyncReset()
}

/** Native array dimensions are retained for indexing even when the port is a single UInt. */
sealed trait SvArray extends SvElement {
  type ChiselType = UInt
  val length: SvIntExpr
  val sample: SvElement
  private[dsv] def chiselType = UInt(Width(totalWidth.size))

  // Multiply from the outermost dimension so symbolic widths render as M * N * W.
  override private[dsv] def totalWidth: SvIntExpr = (unpacked ++ packed).reduceLeft(_ * _)
  // Keep the original shape for ordinary indexing. A whole-array bit view opts the
  // backing declaration into the same one-dimensional layout used by array ports.
  private var bitView = false
  override private[dsv] def flattened: Boolean = port.nonEmpty || bitView
  override private[dsv] def flatIndex: Option[SvExpr.FlatIndex] =
    super.flatIndex.orElse(Some(SvExpr.FlatIndex(this, SvIntExpr.literal(0))))
  override private[dsv] def widthExpr: Option[SvIntExpr] =
    if (flatIndex.exists(_.array.port.nonEmpty)) Some(totalWidth) else super.widthExpr

  /** Use a single flat declaration for reads and writes, including earlier indexed accesses.
    * The rightmost dimension varies fastest. This also applies to arrays inside bundles.
    */
  override def asSvBits: SvExpr = {
    SvExpr.requireActiveModule()
    val backing = flatIndex.get.array
    require(backing.port.nonEmpty || backing._parent.contains(DsvContext.module),
      "Array bit view belongs to another scope")
    backing.bitView = true
    val bits = new SvBits(totalWidth)
    bits.view = Some(this)
    bits
  }

  protected final def inheritElement(): Unit = {
    require(!sample.isInstanceOf[SvEdgeSignal],
      s"SvVec/SvMem cannot contain ${sample.getClass.getSimpleName}, expected a bit-vector payload")
    direction = sample.direction
    flipped = sample.flipped
  }
}

final class SvVec[T <: SvElement] private[dsv] (val length: SvIntExpr, val sample: T)
    extends SvPacked(length * sample.widthExpr.getOrElse(
      throw new IllegalArgumentException("Packed SvVec cannot contain unpacked SvMem"))) with SvArray {
  inheritElement()
  override private[dsv] def packed = length +: sample.packed
}
final class SvMem[T <: SvElement] private[dsv] (val length: SvIntExpr, val sample: T)
    extends SvElement(None) with SvArray {
  inheritElement()
  override private[dsv] def packed = sample.packed
  override private[dsv] def unpacked = length +: sample.unpacked
}

/** Distribute each dimension over the field tree, preserving record structure and directions.
  * Indexing reconstructs the user's bundle type without declaring any new signals.
  */
sealed abstract class SvBundleArray[T <: SvBundle] private[dsv] (
  val length: SvIntExpr,
  gen: => T,
  fallback: String,
  array: SvElement => SvArray
) extends SvBundle {
  private def capture(): T = DsvContext.module.inMode(DsvContext.TypeCapture)(gen)

  private def wrapFields(bundle: SvBundle): Seq[(String, SvData)] = bundle.fields.map { case (name, field) =>
    val wrapped = field match {
      case nested: SvBundle => new SvBundle {
        override private[dsv] lazy val fields = wrapFields(nested)
      }
      case edge: SvEdgeSignal => SvBundle.invalidPayload(name, edge)
      case leaf: SvElement =>
        require(leaf.unbound, "Bundle array requires a fresh SvBundle generator")
        array(leaf)
    }
    wrapped.direction = field.direction
    wrapped.flipped = field.flipped
    name -> wrapped
  }

  private val template = capture()
  direction = template.direction
  flipped = template.flipped
  override private[dsv] lazy val fields = wrapFields(template)
  private val backing = payloadLeaves
  require(backing.nonEmpty, "Bundle array requires at least one payload field")
  override private[dsv] def prefixLeaves(prefix: String): Unit =
    backing.foreach { case (path, signal) =>
      if (signal.port.isEmpty && signal.view.isEmpty) signal.forceAutoSeed(s"${prefix}_$path")
    }
  prefixLeaves(fallback)

  final override def apply(index: SvExpr): T = {
    SvExpr.requireActiveModule()
    val result = capture()
    val leaves = result.payloadLeaves
    require(leaves.size == backing.size, "Bundle array generator changed its payload fields")
    leaves.lazyZip(backing).foreach { case ((path, leaf), (expected, signal)) =>
      val matches = signal match {
        case a: SvArray => a.sample.getClass == leaf.getClass
        case _ => false
      }
      require(path == expected && matches, s"Bundle array generator changed payload field '$expected'")
      require(leaf.unbound, "Bundle array index requires a fresh SvBundle generator")
      leaf.view = Some(signal(index))
    }
    // A selected parent IO bundle can connect directly to an instance with <>.
    // Its leaves still resolve to the original ports through their lvalues.
    portOwner.foreach { owner =>
      def mark(bundle: SvBundle): Unit = {
        bundle.portOwner = Some(owner)
        bundle.fields.foreach {
          case (_, nested: SvBundle) => mark(nested)
          case _ =>
        }
      }
      mark(result)
    }
    result
  }
}

final class SvBundleMem[T <: SvBundle] private[dsv] (n: SvIntExpr, gen: => T)
    extends SvBundleArray[T](n, gen, "bundle_mem", leaf => new SvMem(n, leaf))

final class SvBundleVec[T <: SvBundle] private[dsv] (n: SvIntExpr, gen: => T)
    extends SvBundleArray[T](n, gen, "bundle_vec", leaf => new SvVec(n, leaf))

private[dsv] trait SvDirections {
  protected final def Input[T <: SvData](data: T): T = SvInput(data)
  protected final def Output[T <: SvData](data: T): T = SvOutput(data)
  protected final def Flipped[T <: SvData](data: T): T = SvFlipped(data)
}

/** Bundle fields follow construction order, including fields declared by base classes. */
abstract class SvBundle extends SvExpr(null, None) with SvData with SvDirections with SvAggregate {
  type ChiselType = SvRecord
  // Empty bundles have no leaves from which to infer an IO binding.
  private[dsv] var portOwner: Option[SvModule] = None

  private[dsv] def prefixLeaves(prefix: String): Unit = if (portOwner.isEmpty) {
    fields.foreach {
      case (name, bundle: SvBundle) => bundle.prefixLeaves(s"${prefix}_$name")
      case (name, leaf: SvLeaf) if leaf.port.isEmpty && leaf.scope.nonEmpty =>
        leaf.forceAutoSeed(s"${prefix}_$name")
      case _ =>
    }
  }

  private[dsv] def payloadLeaves: Seq[(String, SvElement)] = fields.flatMap {
    case (name, bundle: SvBundle) => bundle.payloadLeaves.map { case (path, leaf) => s"${name}_$path" -> leaf }
    case (name, signal: SvEdgeSignal) => SvBundle.invalidPayload(name, signal)
    case (name, elem: SvElement) => Seq(name -> elem)
  }

  private def dataLeaves: Seq[SvElement] = payloadLeaves.map(_._2)
  private[dsv] def declarations: Seq[SvLeaf] = dataLeaves

  /** Total payload bits, counting all packed and unpacked elements. Empty bundles have width zero. */
  def getWidth: SvIntExpr = dataLeaves.foldLeft(SvIntExpr.literal(0))((sum, leaf) => sum + leaf.totalWidth)

  /** Pack or assign fields in construction order, first field at the MSB.
    * Arrays of bundles contribute one vector per field, with lane zero at the low end.
    */
  override def asSvBits: SvExpr = {
    SvExpr.requireActiveModule()
    val leaves = dataLeaves
    require(leaves.nonEmpty, "SvBundle.asSvBits requires at least one payload field")
    if (leaves.size == 1) leaves.head.asSvBits
    else SvExpr.concat(leaves.map(l => if (l.widthExpr.isDefined) l else l.asSvBits), multiline = true)
  }

  /** Match fields by name. Either operand may be a local bundle of wires.
    * The port determines direction: module inputs and child outputs drive the wires,
    * while module outputs and child inputs read them. Two local bundles are ambiguous.
    */
  def <>(that: SvBundle)(implicit sourceInfo: chisel3.experimental.SourceInfo): Unit = DsvContext.current match {
    case None => this.chisel <> that.chisel
    case Some(module) => module.bulkConnect(this, that)
  }

  override private[dsv] def autoWire = false
  override private[dsv] def form: SvExpr.Node = throw new IllegalArgumentException("An SV bundle is not a scalar expression")
  private[dsv] lazy val fields: Seq[(String, SvData)] = {
    Iterator.iterate[Class[_]](getClass)(_.getSuperclass).takeWhile(_ != classOf[SvBundle]).flatMap { cls =>
      cls.getDeclaredFields.iterator.filter { f =>
        !f.isSynthetic && !java.lang.reflect.Modifier.isStatic(f.getModifiers) &&
        (classOf[SvExpr].isAssignableFrom(f.getType) ||
          classOf[SvData].isAssignableFrom(f.getType) ||
          classOf[Option[_]].isAssignableFrom(f.getType))
      }.flatMap { f =>
        f.setAccessible(true)
        val value = f.get(this) match {
          case Some(inner) => inner
          case other       => other
        }
        value match {
          case data: SvData => Some(f.getName -> data)
          case _ => None
        }
      }
    }.toVector.sortBy(_._2._id)
  }
  private[dsv] def chiselType = new SvRecord(() => fields.reverseIterator.map { case (name, data) =>
    name -> SvBundle.directed(data.chiselType, data)
  }.to(SeqMap))
  override private[dsv] def bind(data: Data): Unit = {
    super.bind(data)
    val record = data.asInstanceOf[SvRecord]
    fields.foreach { case (name, field) => field.bind(record.elements(name)) }
  }
}

private[dsv] object SvBundle {
  def invalidPayload(name: String, signal: SvEdgeSignal): Nothing =
    throw new IllegalArgumentException(
      s"SvBundle field '$name' has type ${signal.getClass.getSimpleName}, expected a bit-vector payload (SvBits or SvBool)"
    )

  def matchingLeaves(left: SvBundle, right: SvBundle, path: String = "root"): Seq[(SvElement, SvElement)] = {
    val byName = right.fields.toMap
    val names = left.fields.map(_._1)
    require(names.toSet == byName.keySet,
      s"SvBundle <> field mismatch at $path: " +
        s"left [${names.mkString(", ")}], right [${right.fields.map(_._1).mkString(", ")}]")
    left.fields.flatMap { case (name, field) =>
      (field, byName(name)) match {
        case (a: SvBundle, b: SvBundle) => matchingLeaves(a, b, s"$path.$name")
        case (a: SvElement, b: SvElement) => Seq(a -> b)
        case _ => throw new IllegalArgumentException(s"SvBundle <> structure mismatch at $path.$name (bundle vs leaf)")
      }
    }
  }

  def directed(data: Data, sv: SvData): Data = {
    val directed = sv.direction.fold(data)(in => if (in) chisel3.Input(data) else chisel3.Output(data))
    if (sv.flipped) chisel3.Flipped(directed) else directed
  }
}

final class SvRecord private[dsv] (gen: () => SeqMap[String, Data]) extends Record {
  val elements: SeqMap[String, Data] = gen()
  def apply(name: String): Data = elements(name)
}

final class SvDecoupled[T <: SvData] private[dsv] (gen: => T) extends SvBundle {
  val valid = Output(SvBool())
  val bits = Output(gen)
  val ready = Input(SvBool())
}

final class SvValid[+T <: SvData] private[dsv] (gen: => T) extends SvBundle {
  val valid = Output(SvBool())
  val bits = Output(gen)

  def isEmpty: SvExpr = !valid
  def nonEmpty: SvExpr = valid

  /** The payload is meaningful only when valid is asserted. */
  def get: T = bits
  def exists(p: T => SvExpr): SvExpr = valid && p(bits)
  def forall(p: T => SvExpr): SvExpr = !valid || p(bits)

  /** Execute a procedural branch when valid is asserted. */
  def foreach(f: T => Unit): Unit = {
    require(DsvContext.module.procedural, "SvValid.foreach requires a procedural block")
    SvIf(valid) { f(bits) }
    ()
  }

  private def payload(value: SvExpr): SvExpr = (bits, value) match {
    case (left: SvBundle, right: SvBundle) =>
      val fields = SvBundle.matchingLeaves(left, right).map { case (_, leaf) => leaf.asSvBits }
      SvCat(fields: _*)
    case (_: SvBundle, _) | (_, _: SvBundle) =>
      throw new IllegalArgumentException("SvValid payload requires matching bundle types")
    case (_, data: SvData) => data.asSvBits
    case _ => value
  }

  /** Packed payload in field order, or the supplied fallback when empty. */
  def getOrElse(default: SvExpr): SvExpr = SvMux(valid, bits.asSvBits, payload(default))
  def contains(value: SvExpr): SvExpr = valid && (bits.asSvBits === payload(value))

  /** Write a payload and set valid using the enclosing block's assignment semantics. */
  def put(value: SvExpr): Unit = {
    SvValid.writePayload(bits, value)
    valid := true.svb
  }

  /** Drop the current payload without resetting its data. */
  def clear(): Unit = valid := false.svb
}

object SvValid {
  private[dsv] def writePayload(bits: SvData, value: SvExpr): Unit = (bits, value) match {
    case (left: SvBundle, right: SvBundle) =>
      SvBundle.matchingLeaves(left, right).foreach { case (dst, src) => dst.asSvBits := src.asSvBits }
    case (_: SvBundle, _) | (_, _: SvBundle) =>
      throw new IllegalArgumentException("SvValid payload requires matching bundle types")
    case (_, data: SvData) => bits.asSvBits := data.asSvBits
    case _ => bits.asSvBits := value
  }


  def apply[T <: SvData](gen: => T): SvValid[T] = new SvValid(gen)
}
