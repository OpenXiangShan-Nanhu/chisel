// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import java.io.{ByteArrayOutputStream, IOException, InputStream}
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import java.nio.file.attribute.PosixFilePermissions
import java.security.MessageDigest
import java.util.Locale
import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters._

private[dsv] object SvFormatter {
  private val cache = new ConcurrentHashMap[String, String]()
  private val maxCacheEntries = 512

  private val keepStart = "// verilog_format: off  // __DSV_MULTILINE_KEEP__"
  private val keepEnd = "// verilog_format: on  // __DSV_MULTILINE_KEEP__"
  private val keepMarkers = ("(?m)^\\n? *" + keepStart + "\\n|^ *" + keepEnd + "\\n\\n?").r

  // Blank lines keep the disabled region out of neighboring Verible alignment groups.
  def keepMultiline(text: String, indent: String): String =
    s"\n$indent$keepStart\n$text\n$indent$keepEnd\n"

  // Verible collapses short assertions and separates labels from their directives.
  val propertyStart = "// __DSV_PROPERTY_START__"
  val propertyBody = "// __DSV_PROPERTY_BODY__"
  val propertyEnd = "// __DSV_PROPERTY_END__"
  private val propertyLabel = """(?m)^([ ]*(?:always_comb )?[A-Za-z_][A-Za-z0-9_$]*) *:\s*((?:assert|assume|cover) (?:property|final) )""".r

  // Keep always_comb on the directive line and remove the extra level Verible adds to its body.
  private val immediateBlock =
    """(?ms)^( *)always_comb\n +((?:[A-Za-z_][A-Za-z0-9_$]*: )?(?:assert|assume|cover) final \()\n(.*?^\1  \);)""".r

  def formatContract(source: String, stdinName: String): String = {
    val formatted = propertyLabel.replaceAllIn(format(source, stdinName), "$1: $2")
    val result = new StringBuilder
    var indent = ""
    formatted.linesIterator.foreach { line =>
      line.trim match {
        case `propertyStart` => indent = "  "
        case `propertyEnd` => indent = ""
        case `propertyBody` =>
        case _ => result.append(indent).append(line).append('\n')
      }
    }
    immediateBlock.replaceAllIn(result.toString, m => {
      val body = m.group(3).linesIterator.map(_.stripPrefix("  ")).mkString("\n")
      scala.util.matching.Regex.quoteReplacement(s"${m.group(1)}always_comb ${m.group(2)}\n$body")
    })
  }

  private def platformBinary(): (String, String) = {
    val osName = System.getProperty("os.name", "").toLowerCase(Locale.ROOT)
    val osArch = System.getProperty("os.arch", "").toLowerCase(Locale.ROOT)
    val isX64 = osArch == "amd64" || osArch == "x86_64" || osArch == "x64"
    val isArm64 = osArch == "aarch64" || osArch == "arm64"
    if (osName.startsWith("win") && isX64) {
      ("verible-verilog-format-win-x64", "verible-verilog-format-win-x64.exe")
    } else if (osName.contains("linux") && isX64) {
      ("verible-verilog-format-linux-x64", "verible-verilog-format-linux-x64")
    } else if ((osName.startsWith("mac") || osName.contains("darwin")) && isArm64) {
      ("verible-verilog-format-macos-aarch64", "verible-verilog-format-macos-aarch64")
    } else {
      throw new UnsupportedOperationException(
        s"Unsupported platform for bundled verible-verilog-format: os=$osName, arch=$osArch"
      )
    }
  }

  private def readAllBytes(in: InputStream): Array[Byte] = {
    val out = new ByteArrayOutputStream()
    val buf = new Array[Byte](16384)
    var n = in.read(buf)
    while (n >= 0) {
      out.write(buf, 0, n)
      n = in.read(buf)
    }
    out.toByteArray
  }

  private lazy val executable: Path = {
    val (resourceName, exeName) = platformBinary()
    val resourcePath = s"${VeribleConfig.resourcePrefix}/$resourceName"
    val stream = Option(getClass.getResourceAsStream(resourcePath)).getOrElse {
      throw new IllegalStateException(
        s"Bundled verible-verilog-format binary not found on classpath at $resourcePath"
      )
    }
    val bytes = try readAllBytes(stream) finally stream.close()
    val digest = MessageDigest.getInstance("SHA-256").digest(bytes).take(8).map(b => f"$b%02x").mkString
    val dir = Paths.get(System.getProperty("java.io.tmpdir"), "chisel-dsv-verible", s"${VeribleConfig.version}-$digest")
    val target = dir.resolve(exeName)
    if (!Files.exists(target) || Files.size(target) != bytes.length.toLong) {
      Files.createDirectories(dir)
      val tmp = Files.createTempFile(dir, "verible-", ".tmp")
      try {
        Files.write(tmp, bytes)
        try {
          Files.setPosixFilePermissions(tmp, PosixFilePermissions.fromString("rwxr-xr-x"))
        } catch {
          case _: UnsupportedOperationException =>
            tmp.toFile.setExecutable(true, false)
        }
        try {
          Files.move(tmp, target, StandardCopyOption.REPLACE_EXISTING)
        } catch {
          case e: IOException =>
            if (!Files.exists(target) || Files.size(target) != bytes.length.toLong) throw e
        }
      } finally {
        Files.deleteIfExists(tmp)
      }
    }
    target
  }

  private def startReader(stream: InputStream): (Thread, () => Array[Byte]) = {
    @volatile var result: Array[Byte] = Array.emptyByteArray
    @volatile var error: Throwable = null
    val thread = new Thread(new Runnable {
      def run(): Unit = {
        try result = readAllBytes(stream)
        catch { case t: Throwable => error = t }
        finally stream.close()
      }
    })
    thread.setDaemon(true)
    thread.start()
    (thread, () => {
      thread.join()
      if (error != null) throw error
      result
    })
  }

  def format(source: String, stdinName: String): String = {
    val cached = cache.get(source)
    if (cached != null) return cached

    val cmd = Seq(executable.toString) ++ VeribleConfig.flags ++
      Seq("--failsafe_success=false", s"--stdin_name=$stdinName", "-")
    val proc = new ProcessBuilder(cmd.asJava).start()
    val (_, getStdout) = startReader(proc.getInputStream)
    val (_, getStderr) = startReader(proc.getErrorStream)

    val stdin = proc.getOutputStream
    try {
      stdin.write(source.getBytes(UTF_8))
      stdin.flush()
    } catch {
      case _: IOException => ()
    } finally {
      try stdin.close() catch { case _: IOException => () }
    }

    val exitCode = proc.waitFor()
    val stdoutBytes = getStdout()
    val stderrBytes = getStderr()
    if (exitCode != 0) {
      val stderr = new String(stderrBytes, UTF_8)
      throw new IllegalStateException(
        s"verible-verilog-format failed for $stdinName (exit $exitCode):\n$stderr"
      )
    }
    val output = new String(stdoutBytes, UTF_8).replace("\r\n", "\n")
    val formatted = keepMarkers.replaceAllIn(output, "")
    if (cache.size() >= maxCacheEntries) cache.clear()
    cache.put(source, formatted)
    formatted
  }
}
