// SPDX-License-Identifier: Apache-2.0

// Exercise generated calls from outside chisel3, including member access from a contract.
package example.verilog {
  import chisel3.dsv._

  class MemoryImpl(protected val DEPTH: SvIntParam = 4)(
    protected val ADDR_WIDTH: SvIntParam = SvMux(DEPTH === 1, svInt(1), SvLog2Ceil(DEPTH))
  ) extends SvModule with SvExport {
    def this() = this(32)(5)
    def addressWidth: Int = ADDR_WIDTH.getVal
    val addr = SvIO(Input(SvBits(ADDR_WIDTH)))
  }

  class MemoryContract(depth: SvIntExpr = 4) extends MemoryImpl(depth)() with SvContract {
    def this() = this(16)
    SvEnsure(ADDR_WIDTH > 0)
  }

  class SwitchImpl(protected val ENABLE: SvBoolParam = true) extends SvModule with SvExport {
    override def desiredName = "Switch"
    def this() = this(false)
    def enabled: Boolean = ENABLE.getVal
  }

  class SwitchContract(enabledArg: SvBoolExpr = true)(check: Boolean = true)
      extends SwitchImpl(enabledArg) with SvContract {
    def this() = this(false)(false)
    if (check) SvEnsure(ENABLE)
  }

  class SwitchFpv extends SwitchImpl() with SvFpvTarget
}

package chisel3.dsv {
  import example.verilog._
  import org.scalatest.funsuite.AnyFunSuite

  class DsvFactorySpec extends AnyFunSuite {
    private def factory(cls: Class[_ <: SvModule]): SvModuleFactory = {
      val suffix =
        if (classOf[SvFpvTarget].isAssignableFrom(cls)) "DsvFpvTargetFactory"
        else if (classOf[SvContract].isAssignableFrom(cls)) "DsvContractFactory"
        else "DsvExportFactory"
      SvIndex.loadFactory(cls.getName + suffix, cls.getClassLoader)
    }

    test("FPV factories name the target class and point to the DUT even when it overrides desiredName") {
      val target = factory(classOf[SwitchFpv])
      assert(target.moduleName == "SwitchFpv")
      assert(target.targetClass == classOf[SwitchImpl].getName)
      val err = intercept[IllegalArgumentException](SvExporter.emit(new SwitchFpv))
      assert(err.getMessage.contains("SvFpvTarget"), err.getMessage)
    }

    test("export and contract factories use the defaulted primary constructor despite auxiliary constructors") {
      assert(factory(classOf[MemoryImpl]).moduleName == "MemoryImpl")
      assert(factory(classOf[SwitchImpl]).moduleName == "Switch")
      for (cls <- Seq(classOf[MemoryImpl], classOf[MemoryContract])) {
        val source = SvExporter.emit({
          val memory = factory(cls).create().asInstanceOf[MemoryImpl]
          assert(memory.addressWidth == 2)
          memory
        }, fpv = true).head.text.filterNot(_.isWhitespace)
        assert(source.contains("parameterintegerDEPTH=4,parameterintegerADDR_WIDTH=(DEPTH==1)?1:$clog2(DEPTH)"), source)
      }
      for (cls <- Seq(classOf[SwitchImpl], classOf[SwitchContract])) {
        val source = SvExporter.emit({
          val switch = factory(cls).create().asInstanceOf[SwitchImpl]
          assert(switch.enabled)
          switch
        }, fpv = true).head.text.filterNot(_.isWhitespace)
        assert(source.contains("parameterbitENABLE=1'b1"), source)
      }
    }
  }
}
