// SPDX-License-Identifier: Apache-2.0

package svsimTests

import java.nio.file.Files
import org.scalatest.funspec.AnyFunSpec
import svsim._
import svsimTests.Resources.TestWorkspace

class QuestaSpec extends AnyFunSpec {
  it("runs signed ports, sentinel ticks, log reads and VCD tracing in batch mode") {
    val backend = try questa.Backend.initializeFromProcessEnvironment()
    catch { case e: Backend.Exceptions.FailedInitialization => cancel(e.getMessage) }
    val workspace = new Workspace("test_run_dir/QuestaSpec/GCD with spaces")
    workspace.reset()
    workspace.elaborateGCD()
    val sim = workspace.compile(backend)(
      "qsim",
      CommonCompilationSettings(),
      questa.Backend.CompilationSettings(),
      None,
      false
    )
    sim.run(traceEnabled = true) { c =>
      val a = c.port("a")
      val clk = c.port("clock")
      for (i <- 0 until 1100) a.set(i)
      a.set(-24)
      assert(a.get(isSigned = true).asBigInt == -24)
      c.port("b").set(36)
      c.port("loadValues").set(1)
      clk.tick(1, 1, 0, 1)
      c.port("loadValues").set(0)
      val elapsed = clk.tick(1, 10, 0, 1, Some((c.port("isValid"), BigInt(1))))
      assert(elapsed > 0 && elapsed < 10)
      assert(c.port("result").get().asBigInt == 12)
      assert(c.readLog().contains("Calculated GCD"))
    }
    assert(Files.size(sim.workingDirectory.resolve("trace.vcd")) > 0)
  }
}
