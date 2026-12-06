// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import chisel3.dsv.verif._
import org.scalatest.funsuite.AnyFunSuite

class DsvVerifSpec extends AnyFunSuite {
  class ModelImpl(protected val WIDTH: SvIntParam = 8) extends SvModule {
    val clock = SvIO(Input(SvClock()))
    val reset = SvIO(Input(SvAsyncReset()))
    val push = SvIO(Input(SvBool()))
    val pop = SvIO(Input(SvBool()))
    val tag = SvIO(Input(SvBits(4)))
    val din = SvIO(Input(SvBits(WIDTH)))
    val unused = SvIO(Input(SvBool()))
  }

  test("SvValid registers support software-style queries and procedural updates") {
    class Slot extends ModelImpl {
      val pending = SvReg(SvValid(SvBits(WIDTH)))
      val previous = SvReg(SvBits(WIDTH))
      val result = SvIO(Output(SvBits(WIDTH)))
      val hit = SvIO(Output(SvBool()))
      val present = SvIO(Output(SvBool()))
      val safe = SvIO(Output(SvBool()))
      SvAlwaysFF(clock, reset) {
        SvIf(reset) {
          pending.clear()
        }.SvElif(push) {
          pending.put(din + 1.svb(WIDTH))
        }.SvElif(pop) {
          pending.clear()
        }
      }
      SvAlwaysFF(clock) { pending.foreach(x => previous := x) }
      result := pending.getOrElse(previous)
      hit := pending.contains(din)
      present := pending.exists(_.orR)
      safe := pending.forall(_ === previous)
    }
    val text = SvExporter.emit(new Slot).last.text.filterNot(_.isWhitespace)
    Seq("pending_bits<=din+", "pending_valid<=1'b1", "pending_valid<=1'b0",
      "if(pending_valid)beginprevious<=pending_bits", "pending_valid?pending_bits:previous",
      "pending_valid&&pending_bits==din", "pending_valid&&|pending_bits", "!pending_valid||pending_bits==previous")
      .foreach(part => assert(text.contains(part), text))
  }

  test("checked SvValid updates handle bundle fields by name and indexed storage") {
    class Transaction extends SvBundle {
      val addr = SvBits(4)
      val data = SvBits(8)
    }
    class PendingContract extends ModelImpl with SvContract {
      val entry = SvReg(SvMem(16, SvValid(new Transaction)))
      val incoming = new SvBundle {
        val data = SvBits(8)
        val addr = SvBits(4)
      }
      incoming.data := din
      incoming.addr := tag
      SvAlwaysFF(clock, reset) {
        SvIf(reset) {
          SvFor(0, 16) { i => entry(i).clear() }
        }.SvElif(push) {
          entry(tag).insert(incoming)
        }.SvElif(pop) {
          entry(tag).remove()
        }
      }
      SvClocked(clock, reset) {
        SvEnsure(SvWhen(entry(tag).nonEmpty)(entry(tag).get.addr === tag))
        SvCover(entry(tag).contains(incoming))
      }
    }
    val text = SvExporter.emit(new PendingContract, fpv = true).head.text.filterNot(_.isWhitespace)
    Seq("assert(!entry_valid[tag]);", "assert(entry_valid[tag]);", "entry_bits_addr[tag]<=incoming_addr;",
      "entry_bits_data[tag]<=incoming_data;", "entry_valid[tag]<=1'b1;", "entry_valid[tag]<=1'b0;",
      "{entry_bits_addr[tag],entry_bits_data[tag]}=={incoming_addr,incoming_data}")
      .foreach(part => assert(text.contains(part), text))
    val standard = SvExporter.emit(new PendingContract).head.text.filterNot(_.isWhitespace)
    assert(standard.contains("assert(!entry_valid[tag]);"), standard)
    assert(standard.contains("entry_bits_data[tag]<=incoming_data;"), standard)
    assert(!standard.contains("assertproperty") && !standard.contains("coverproperty"), standard)
  }

  test("checked SvValid updates are contract-only and payload shape mismatches are rejected") {
    val checked = intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl {
      val entry = SvReg(SvValid(SvBits(WIDTH)))
      SvAlwaysFF(clock) { entry.insert(din) }
    }))
    assert(checked.getMessage.contains("requires an active SvContract"))
    val shape = intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl {
      val entry = SvReg(SvValid(new SvBundle { val addr = SvBits(4) }))
      val value = new SvBundle { val data = SvBits(4) }
      SvAlwaysFF(clock) { entry.put(value) }
    }))
    assert(shape.getMessage.contains("field mismatch"))
  }

  class BoundedContract extends ModelImpl with SvContract {
    val fifo = SvFifo(3, SvBits(WIDTH))
    val board = SvScoreboard(16, SvBits(WIDTH))
    val pending = SvCounter(3)
    SvAlwaysFF(clock, reset) {
      SvIf(reset) {
        fifo.clear()
        board.clear()
        pending.clear()
      }.SvElse {
        fifo.update(push, din, pop)
        board.update(push, tag, din, pop, tag)
        pending.update(push, pop)
      }
    }
    SvClocked(clock, reset) {
      SvEnsure(pending.value === fifo.size)
      SvEnsure(SvWhen(pop)(board(tag).contains(fifo.front)))
      SvCover(fifo.isFull && push && pop)
    }
  }

  test("bounded models use named finite storage and guard updates") {
    val text = SvExporter.emit(new BoundedContract, fpv = true).head.text.filterNot(_.isWhitespace)
    Seq("fifo_entries_data[fifo_tail]<=din", "fifo_head", "fifo_size", "pending", "board_valid[tag]",
      "board_bits[tag]<=din", "fifo_entries_data[fifo_head]", "assert(!pop||")
      .foreach(part => assert(text.contains(part), text))
  }

  test("bounded storage requires a contract and positive capacity") {
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl { val count = SvCounter(1) }))
    class EmptyContract extends ModelImpl with SvContract { val fifo = SvFifo(0, SvBool()) }
    intercept[IllegalArgumentException](SvExporter.emit(new EmptyContract))
  }

  class CountsContract extends ModelImpl with SvContract {
    val count = SvFn.int(WIDTH) { bits =>
      sv"""
        int total;
        total = 0;
        for (int i = 0; i < $WIDTH; i++)
          if ($bits[i]) total++;
        return total;
      """
    }
    val lookup = SvFn.bool(SvBits(WIDTH), SvInt()) { (bits, offset) =>
      sv"return $bits[$offset] && $push;"
    }
    val mask = SvFn.bits(WIDTH)(WIDTH) { bits =>
      sv"return $bits & ${din | din};"
    }
    val identity = SvFn.int(WIDTH) { req => sv"$req" }
    val isSet = SvFn.bool(SvBits(WIDTH)) { req => sv"return $$onehot($req);" }
    val delta = SvFn.signed(WIDTH)(WIDTH, WIDTH) { (a, b) => sv"return $a - $b;" }
    val difference = delta(din, din)
    val selected = SvMux(push, difference, delta(din, din))
    val any = SvFn.bool(4) { value => sv"return |$value;" }
    SvEnsure(selected === 0)
    SvEnsure(any(tag) === tag.orR)
    SvEnsure(lookup(din, 0) === (din(0) && push))
    SvEnsure(identity(din) === din)
    SvEnsure(isSet(din) === SvOneHot(din))
    SvEnsure(mask(din) === din)
    SvEnsure(count(din) === SvCountOnes(din))
    SvEnsure(SvOneHot(din) === (SvCountOnes(din) === 1))
    SvEnsure(SvOneHot0(din) === (SvCountOnes(din) <= 1))
    SvEnsure(SvIsUnknown(din) === (SvCountBits(din, 'x', 'z') =/= 0))
  }

  class CollectionsContract extends ModelImpl with SvContract {
    val pending = SvQueue(SvBits(WIDTH))
    val expected = SvAssoc(SvBits(4), SvBits(WIDTH))
    SvAlways(clock, reset) {
      SvIf(reset) {
        pending.clear()
        expected.clear()
      }.SvElse {
        SvIf(pop && pending.nonEmpty) {
          pending.popFront()
          expected.delete(tag)
        }
        SvIf(push) {
          pending.pushBack(din)
          expected.put(tag, din)
        }
      }
    }
    SvClocked(clock, reset) {
      SvEnsure(!pop || pending.nonEmpty)
      SvEnsure(!pop || (expected.exists(tag) && (expected(tag) === pending.front)))
      SvEnsure(expected.size === pending.size)
      SvCover(pending.nonEmpty && (pending.back === din))
    }
  }

  private def compact(gen: => SvModule): String = SvExporter.emit(gen, fpv = true).head.text.filterNot(_.isWhitespace)

  test("automatic functions and SV bit-counting functions stay inside the contract") {
    val text = compact(new CountsContract)
    Seq("functionautomaticintcount(inputlogic[WIDTH-1:0]", "for(inti=0;i<WIDTH;i++)", "total++;",
      "returntotal;endfunction", "count(din)==$countones(din)", "$onehot(din)", "$onehot0(din)",
      "$countbits(din,1'bx,1'bz)", "functionautomaticlogiclookup(", ",inputint", "lookup(din,0)",
      "functionautomaticlogic[WIDTH-1:0]mask(", "&(din|din)", "inputwirepush",
      "functionautomaticintidentity(", "return$onehot(", "functionautomaticlogicsigned[WIDTH-1:0]delta(",
      "wiresigned[WIDTH-1:0]difference=delta(din,din)", "wiresigned[WIDTH-1:0]selected=",
      "functionautomaticlogicany(inputlogic[3:0]")
      .foreach(s => assert(text.contains(s), text))
    assert("""functionautomaticintidentity\(inputlogic\[WIDTH-1:0\](\w+)\);return\1;endfunction""".r
      .findFirstIn(text).nonEmpty, text)
    assert(!text.contains("wire[WIDTH-1:0]signal"))
    assert(!text.contains("unused") && !text.contains("clock"))
    assert(!compact(new ModelImpl).contains("function"))
  }

  test("contract counters and function outputs retain signed four-state integer semantics") {
    class IntegerContract extends ModelImpl with SvContract {
      val used = SvReg(SvInteger())
      val identity = SvFn.integer(SvInteger()) { value => sv"$value" }
      val removed = SvCountOnes(din)
      val left = used - removed
      val next = SvMux(push, identity(left), used + 1)
      SvAlwaysFF(clock, reset) {
        SvIf(reset) { used := 0 }.SvElse { used := next }
      }
    }
    val text = compact(new IntegerContract)
    Seq("integerused;", "functionautomaticintegeridentity(inputinteger", "wireintegerremoved=$countones(din);",
      "wireintegerleft=used-removed;", "wireintegernext=push?identity(left):used+1;")
      .foreach(s => assert(text.contains(s), text))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl { val count = SvInteger() }))
    val error = intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      val used = SvReg(SvInteger())
      val bad = SvFn.integer(used) { value => sv"$value" }
    }))
    assert(error.getMessage.contains("fresh input type"))
  }

  test("queue and associative array operations preserve ordering, name inference and port capture") {
    val text = compact(new CollectionsContract)
    Seq("logic[WIDTH-1:0]pending[$];", "logic[WIDTH-1:0]expected[logic[3:0]];",
      "pending.delete();", "expected.delete();", "void'(pending.pop_front());", "expected.delete(tag);",
      "pending.push_back(din);", "expected[tag]=din;", "expected.exists(tag)", "expected[tag]==pending[0]",
      "expected.size()==pending.size()", "pending[$]==din", "inputwire[3:0]tag", "inputwire[WIDTH-1:0]din")
      .foreach(s => assert(text.contains(s), text))
    assert(text.indexOf("pop_front") < text.indexOf("push_back"))
    assert(!text.contains("unused") && !compact(new ModelImpl).contains("pending"))
  }

  test("verification declarations and side effects require the correct scope") {
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl { val q = SvQueue(SvBool()) }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl { val x = SvCountOnes(din) }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      val m = SvAssoc(SvBits(4), SvBool())
      SvClocked(clock) { m.delete(tag) }
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      val q = SvQueue(din)
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      val zeroWidth = SvFn.bits(0)(1) { x => sv"$x" }
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      val bad = SvFn.int(din) { bits => sv"return $bits;" }
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      val identity = SvFn.int(WIDTH) { bits => sv"return $bits;" }
      SvEnsure(identity(din, tag) === 0)
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl {
      val bad = SvFn.int(SvBool()) { bit => sv"return $bit;" }
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      var local: SvQueue = _
      SvIf(WIDTH > 1, "gen_queue") { local = SvQueue(SvBits(WIDTH)) }
      SvEnsure(local.nonEmpty)
    }))
    intercept[IllegalArgumentException](SvExporter.emit(new ModelImpl with SvContract {
      SvEnsure(SvCountBits(din, '?') === 0)
    }))
  }
}
