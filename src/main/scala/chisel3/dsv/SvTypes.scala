// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.{Bool, Clock, Data, Record, UInt, Width}
import scala.collection.immutable.SeqMap
import SvExpr.Atom

/** Base of SV port types (1D scalars/bit vectors, clocks/resets, and bundles). Call `.chisel` on a bound IO. */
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

  def :=(rhs: ChiselType)(implicit sourceInfo: chisel3.experimental.SourceInfo): Unit = chisel := rhs
}

object SvData {
  import scala.language.implicitConversions

  implicit def svBitsToUInt(sv: SvBits): UInt = sv.chisel
  implicit def svBoolToBool(sv: SvBool): Bool = sv.chisel
  implicit def svClockToClock(sv: SvClock): Clock = sv.chisel
  implicit def svAsyncResetToAsyncReset(sv: SvAsyncReset): chisel3.AsyncReset = sv.chisel
}

/** A legal unpacked-array element. */
sealed abstract class SvElement private[dsv] (width: Option[SvIntExpr]) extends SvLeaf(width) {
  private[dsv] def element: Option[SvElement] = None
  override private[dsv] def shape = Some(this)
}

/** A legal packed-array element. */
sealed abstract class SvPacked private[dsv] (width: SvIntExpr) extends SvElement(Some(width))

abstract class SvLeaf private[dsv] (width: Option[SvIntExpr]) extends SvExpr(null, width) {
  private[dsv] var kind = "wire"
  private[dsv] var port: Option[(Boolean, () => String)] = None
  private[dsv] var scope: Option[SvBlock] = None
  private[dsv] var attributes = Vector.empty[(String, String)]
  private[dsv] def packed: Seq[SvIntExpr] = Seq.empty
  private[dsv] def unpacked: Seq[SvIntExpr] = Seq.empty
  private[dsv] def name: String = port.map(_._2()).orElse(scope.map(_.name(this, "signal"))).getOrElse {
    throw new IllegalArgumentException("Unbound DSV signal")
  }
  override private[dsv] def autoWire = false
  override private[dsv] def form: SvExpr.Node = Atom(() => name)
  override private[dsv] def lvalues = Some(Seq(this))

  def attr(key: String, value: String): this.type = {
    attributes :+= DsvContext.identifier(key) -> value
    this
  }
}

final class SvBits private[dsv] (width: SvIntExpr) extends SvPacked(width) with SvData {
  type ChiselType = UInt
  private[dsv] def chiselType = UInt(Width(width.size))
  override private[dsv] def packed = Seq(width)
}
final class SvBool private[dsv] () extends SvPacked(SvIntExpr.literal(1)) with SvData {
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
sealed abstract class SvEdgeSignal private[dsv] () extends SvLeaf(SvExpr.oneBit) with SvData with SvSensitivity {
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

final class SvVec[T <: SvPacked] private[dsv] (n: SvIntExpr, val sample: T)
    extends SvPacked(n * sample.widthExpr.get) {
  override private[dsv] def element = Some(sample)
  override private[dsv] def packed = n +: sample.packed
}
final class SvMem[T <: SvElement] private[dsv] (n: SvIntExpr, val sample: T) extends SvElement(None) {
  override private[dsv] def element = Some(sample)
  override private[dsv] def packed = sample.packed
  override private[dsv] def unpacked = n +: sample.unpacked
}

private[dsv] trait SvDirections {
  protected final def Input[T <: SvData](data: T): T = SvInput(data)
  protected final def Output[T <: SvData](data: T): T = SvOutput(data)
  protected final def Flipped[T <: SvData](data: T): T = SvFlipped(data)
}

/** Bundle fields follow construction order, including fields declared by base classes. */
abstract class SvBundle extends SvExpr(null, None) with SvData with SvDirections {
  type ChiselType = SvRecord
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
          case leaf: SvLeaf =>
            throw new IllegalArgumentException(
              s"SV IO bundle field '${f.getName}' cannot be ${leaf.getClass.getSimpleName}; only SvBits, SvBool, SvClock, SvAsyncReset, or SvBundle are allowed"
            )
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
