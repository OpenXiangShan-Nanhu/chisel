// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv.verif

import chisel3.dsv._

/** Fixed storage for clocked contract models. Name each backing register after its Scala binding. */
sealed abstract class SvBounded private[verif] (capacity: SvIntExpr) extends SvNamed {
  contract("Bounded model").requireConcurrent("Bounded model")
  require(capacity.value.forall(n => n > 0 && n.isValidInt), "Capacity must be a positive signed integer")

  private[verif] def registers: Seq[(String, SvNamed)]
  private[chisel3] override def forceAutoSeed(seed: String): this.type = {
    if (!SvExpr.syntheticSeed(seed)) {
      super.forceAutoSeed(seed)
      seedOpt.foreach { base =>
        registers.foreach { case (suffix, reg) => reg.forceAutoSeed(base + suffix) }
      }
    }
    this
  }
}

/** Occupancy in [0, limit]. Update once per edge. A simultaneous release and acquisition cancel.
  * Release always consumes a previously occupied slot, including when both events occur.
  */
final class SvCounter private (limit: SvIntExpr) extends SvBounded(limit) {
  val value = SvReg(SvInteger())
  private[verif] def registers = Seq("" -> value)

  def isEmpty: SvExpr = value === 0
  def nonEmpty: SvExpr = value =/= 0
  def isFull: SvExpr = value === limit
  def clear(): Unit = value := 0

  def update(inc: SvExpr, dec: SvExpr): Unit = {
    checkUpdate(!dec || nonEmpty)
    checkUpdate(!inc || dec || !isFull)
    SvIf(inc && !dec) {
      value := value + 1
    }.SvElif(dec && !inc) {
      value := value - 1
    }
    ()
  }
}

object SvCounter {
  def apply(limit: SvIntExpr): SvCounter = new SvCounter(limit)
}

/** Bounded, ordered reference queue. Read front before the edge and only while nonEmpty.
  * A push and pop can replace the front of a full queue, including at depth one.
  */
final class SvFifo[T <: SvData] private (depth: SvIntExpr, gen: => T) extends SvBounded(depth) {
  private class Entry extends SvBundle {
    val data = gen
  }
  private val entries = SvReg(SvMem(depth, new Entry))
  private val head = SvReg(SvInteger())
  private val tail = SvReg(SvInteger())
  private val count = SvCounter(depth)
  private[verif] def registers = Seq("_entries" -> entries, "_head" -> head, "_tail" -> tail, "_size" -> count)

  def size: SvExpr = count.value
  def isEmpty: SvExpr = count.isEmpty
  def nonEmpty: SvExpr = count.nonEmpty
  def isFull: SvExpr = count.isFull
  def front: T = entries(head).data

  def clear(): Unit = {
    head := 0
    tail := 0
    count.clear()
  }

  private def next(index: SvExpr): SvExpr = SvMux(index === (depth - 1), 0, index + 1)

  def update(push: SvExpr, value: SvExpr, pop: SvExpr): Unit = {
    count.update(push, pop)
    SvIf(push) {
      SvValid.writePayload(entries(tail).data, value)
      tail := next(tail)
    }
    SvIf(pop) { head := next(head) }
    ()
  }
}

object SvFifo {
  def apply[T <: SvData](depth: SvIntExpr, gen: => T): SvFifo[T] = new SvFifo(depth, gen)
}

/** One outstanding transaction per ID. IDs range from 0 through capacity - 1.
  * Use update for simultaneous events. A same-ID replacement consumes the old entry first.
  */
final class SvScoreboard[T <: SvData] private (capacity: SvIntExpr, gen: => T) extends SvBounded(capacity) {
  private val slots = SvReg(SvMem(capacity, SvValid(gen)))
  private[verif] def registers = Seq("" -> slots)

  def apply(id: SvExpr): SvValid[T] = slots(id)
  def inRange(id: SvExpr): SvExpr = (id >= 0) && (id < capacity)
  def contains(id: SvExpr): SvExpr = inRange(id) && slots(id).valid

  def clear(): Unit = SvFor(0, capacity) { i => slots(i).clear() }

  def insert(id: SvExpr, value: SvExpr): Unit = {
    checkUpdate(inRange(id))
    slots(id).insert(value)
  }

  def remove(id: SvExpr): Unit = {
    checkUpdate(inRange(id))
    slots(id).remove()
  }

  def update(push: SvExpr, id: SvExpr, value: SvExpr, pop: SvExpr, retiredId: SvExpr): Unit = {
    SvIf(push && pop && (id === retiredId)) {
      checkUpdate(contains(id))
      slots(id).put(value)
    }.SvElse {
      SvIf(pop) { remove(retiredId) }
      SvIf(push) { insert(id, value) }
    }
  }
}

object SvScoreboard {
  def apply[T <: SvData](capacity: SvIntExpr, gen: => T): SvScoreboard[T] = new SvScoreboard(capacity, gen)
}
