// SPDX-License-Identifier: Apache-2.0
package svsim.questa

import java.io.File
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, StandardCopyOption}
import svsim.{Backend => BackendApi, _}

object Backend {
  final case class CompilationSettings(
    vlogArgs: Seq[String] = Seq.empty,
    vsimArgs: Seq[String] = Seq.empty
  ) extends BackendApi.Settings

  def initializeFromProcessEnvironment(): Backend = {
    def tool(name: String): String = {
      val executable = if (File.separatorChar == '\\') name + ".exe" else name
      Option(System.getenv("PATH")).getOrElse("").split(File.pathSeparator).iterator
        .map(dir => new File(dir, executable)).find(f => f.isFile && f.canExecute)
        .map(_.getAbsolutePath)
        .getOrElse(throw new BackendApi.Exceptions.FailedInitialization(s"QuestaSim: cannot find $name on PATH"))
    }
    new Backend(tool("vlib"), tool("vlog"), tool("vsim"))
  }
}

/** QuestaSim batch backend. The simulator's Tcl interpreter drives the svsim protocol. */
final class Backend private (vlib: String, vlog: String, vsim: String) extends BackendApi {
  type CompilationSettings = Backend.CompilationSettings
  def escapeDefine(s: String): String = s
  def assertionFailed = """^(?:#\s*)?\*\*\s+(?:Error|Fatal)(?:\s+\(suppressible\))?:.*""".r

  def generateParameters(
    outputBinaryName:        String,
    topModuleName:           String,
    additionalHeaderPaths:   Seq[String],
    commonSettings:          CommonCompilationSettings,
    backendSpecificSettings: CompilationSettings
  ): BackendApi.Parameters = {
    val s = commonSettings
    // Questa 10.7c drops the delay marker after CIRCT's empty INIT_RANDOM macro.
    val defines = s.verilogPreprocessorDefines.map(_.name).toSet
    val customInit = defines("INIT_RANDOM") || backendSpecificSettings.vlogArgs.exists(_.startsWith("+define+INIT_RANDOM="))
    val initRandom = Option.when(
      (defines("RANDOMIZE_REG_INIT") || defines("RANDOMIZE_MEM_INIT")) && !customInit
    )("+define+INIT_RANDOM=;")
    // A bind at compilation-unit scope only takes effect when that unit is elaborated.
    val flags = Seq("-quiet", "-sv", "-work", "work", "-mfcu", "-cuname", "svsimUnit") ++
      s.defaultTimescale.toSeq.flatMap(t => Seq("-timescale", t.toString)) ++
      s.verilogPreprocessorDefines.map(_.toCommandlineArgument(this)) ++ initRandom ++
      (s.includeDirs.toSeq.flatten ++ additionalHeaderPaths).map("+incdir+" + _) ++
      s.libraryPaths.toSeq.flatten.flatMap(p => Seq("-y", p)) ++
      s.libraryExtensions.toSeq.flatten.map("+libext+" + _) ++ backendSpecificSettings.vlogArgs
    val runtime = Seq("-batch", "-quiet", "-nostdout", "-keepstdout", "-voptargs=+acc", "-onfinish", "exit") ++
      s.defaultTimescale.toSeq.flatMap(t => Seq("-t", t.precision.toString)) ++
      s.linkLibraryPaths.flatMap(p => Seq("-sv_lib", p.stripSuffix(".dll").stripSuffix(".so"))) ++
      backendSpecificSettings.vsimArgs ++ Seq(topModuleName, "svsimUnit") ++ s.simulationSettings.plusArgs.map(_.simulatorFlags)
    val tick = s.defaultTimescale.toSeq.map { ts =>
      "SVSIM_TICK" -> s"${ts.precision.magnitude} ${ts.precision.unit}"
    }
    import BackendApi.Parameters.Invocation
    BackendApi.Parameters(vlog, Invocation(flags, Nil),
      Invocation(runtime, tick ++ Seq("SVSIM_SIMULATION_TRACE" -> s.simulationSettings.traceFileStem)))
  }

  private[svsim] def compile(
    dir: File, dut: ModuleInfo, params: BackendApi.Parameters, sources: Seq[String],
    cwd: Option[String], verbose: Boolean
  ): Simulation = {
    val work = dir.toPath.toAbsolutePath.normalize()
    val log = work.resolve("compilation-log.txt")
    Files.deleteIfExists(log)
    def run(args: Seq[String]): Unit = {
      val status = new ProcessBuilder(args: _*).directory(dir).redirectErrorStream(true)
        .redirectOutput(ProcessBuilder.Redirect.appendTo(log.toFile)).start().waitFor()
      if (status != 0) throw new Exception(s"${args.head} failed ($status):\n" + new String(Files.readAllBytes(log), UTF_8))
    }
    val ports = dut.ports.map { p =>
      val kind = if (p.isSettable) "reg" else "wire"
      val init = if (p.isSettable) " = '0" else ""
      s"  $kind [$$bits(${dut.instanceName}.${p.name})-1:0] ${p.name}$init;"
    }
    val conns = dut.ports.map(p => s".${p.name}(${p.name})").mkString(",\n    ")
    val bench = Seq(s"module ${Workspace.testbenchModuleName};") ++ ports ++ Seq(
      s"  ${dut.name} ${dut.instanceName} (\n    $conns\n  );", "endmodule", "")
    Files.write(work.resolve("testbench.sv"), bench.mkString("\n").getBytes(UTF_8))
    val script = getClass.getResourceAsStream("/questa-driver.tcl")
    try Files.copy(script, work.resolve("driver.do"), StandardCopyOption.REPLACE_EXISTING)
    finally script.close()
    val portList = dut.ports.map(p => s"/${Workspace.testbenchModuleName}/${p.name}").mkString(" ")
    Files.write(work.resolve("ports.tcl"), s"set ports {$portList}\n".getBytes(UTF_8))

    require(!sources.exists(p => Seq(".c", ".cc", ".cpp").exists(p.endsWith)),
      "QuestaSim: supply compiled DPI libraries via linkLibraryPaths")
    val hdl = sources.filter(p => p.endsWith(".v") || p.endsWith(".sv"))
    val fileList = hdl.map(p => "\"" + p.replace('\\', '/') + "\"").mkString("", "\n", "\n")
    Files.write(work.resolve("sources.f"), fileList.getBytes(UTF_8))
    run(Seq(vlib, "work"))
    run(Seq(params.compilerPath) ++ params.compilerInvocation.arguments ++ Seq("-f", "sources.f", "testbench.sv"))
    if (verbose) print(new String(Files.readAllBytes(log), UTF_8))

    def path(file: String): String = work.resolve(file).toString.replace('\\', '/')
    val simulationLog = path("simulation-log.txt")
    val args = Seq("-lib", path("work"), "-l", simulationLog, "-wlf", path("vsim.wlf")) ++
      params.simulationInvocation.arguments ++ Seq("-do", "do {" + path("driver.do") + "}")
    val env = params.simulationInvocation.environment.toMap + ("SVSIM_SIMULATION_LOG" -> simulationLog)
    new Simulation(vsim, Simulation.Settings(cwd, args, env), work.toString, dut)
  }
}
