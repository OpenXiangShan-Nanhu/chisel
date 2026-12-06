// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import SvExpr._
import SvStmt._

private[dsv] object SvRenderer {
  private def unlessBlackboxed(target: String, lines: Seq[String]): Seq[String] =
    Seq(s"`ifndef DSV_FPV_BLACKBOX_$target") ++ lines ++ Seq("`endif")

  final case class ContractSources(definition: SvSource, instance: String, e2e: Boolean)

  private def precedence(n: Node): Int = n match {
    case Mux(_, _, _) => 1
    case Binary(op, _, _) => op match {
      case "||" => 2
      case "&&" => 3
      case "|" => 4
      case "^" => 5
      case "&" => 6
      case "==" | "!=" => 7
      case "<" | "<=" | ">" | ">=" => 8
      case "<<" | ">>" => 9
      case "+" | "-" => 10
      case "*" | "/" | "%" => 11
    }
    case Unary(_, _) => 12
    case _ => 13
  }

  def expr(e: SvExpr): String = render(e.form)

  private def property(p: SvProperty): String = {
    import SvProperty._
    def group(term: SvProperty): String = term match {
      case True => "1'b1"
      case _ => s"(${property(term)})"
    }
    p match {
      case True => "1'b1"
      case Sample(x) => expr(x)
      case Named(_, definition) => definition.name
      case Concat(left, delay, right) => s"${group(left)} ##$delay ${group(right)}"
      case Repetition(seq, count) => s"${group(seq)}[*$count]"
      case Within(seq, window) => s"${group(seq)} within ${group(window)}"
      case Throughout(cond, seq) => s"(${expr(cond)}) throughout ${group(seq)}"
      case UnaryProperty(op, value) => s"$op ${group(value)}"
      case BinaryProperty(left, op, right) => s"${group(left)} $op ${group(right)}"
    }
  }

  private def samplingEvent(clock: SvClock, reset: Option[SvExpr]): String =
    s"@(posedge ${expr(clock)})" + reset.fold("")(r => s" disable iff (${expr(r)})")

  private def render(n: Node): String = {
    def operand(e: SvExpr, threshold: Int): String = {
      val node = e.form
      val text = render(node)
      if (precedence(node) < threshold) s"($text)" else text
    }
    n match {
      case Atom(text) => text()
      case Literal(text, _) => text
      case Unary(op, arg) =>
        val threshold = if (arg.form.isInstanceOf[Unary]) 13 else 12
        s"$op${operand(arg, threshold)}"
      case Binary(op, lhs, rhs) =>
        val prec = precedence(n)
        def side(e: SvExpr, threshold: Int): String = e.form match {
          case Binary(inner, _, _) if (prec >= 4 && prec <= 6 && precedence(e.form) >= 7 && precedence(e.form) <= 10) ||
              (prec >= 7 && prec <= 9 && precedence(e.form) >= 4 && precedence(e.form) <= 6) ||
              (prec == 9 && precedence(e.form) == 10) ||
              (op == "||" && inner == "&&") => s"(${expr(e)})"
          case Binary(inner, _, _) if inner == op && Set("&&", "||", "&", "|", "^").contains(op) => expr(e)
          case Unary(inner, _) if prec >= 4 && prec <= 6 && Set("&", "|", "^").contains(inner) => s"(${expr(e)})"
          case _ => operand(e, threshold)
        }
        s"${side(lhs, prec)} $op ${side(rhs, prec + 1)}"
      case Mux(cond, yes, no) =>
        val condition = cond.form match {
          case _: Binary => s"(${expr(cond)})"
          case _ => operand(cond, 2)
        }
        val thenBranch = yes.form match {
          case _: Mux => s"(${expr(yes)})"
          case _ => expr(yes)
        }
        s"$condition ? $thenBranch : ${expr(no)}"
      case Select(base, index, span) => s"${operand(base, 13)}[${expr(index)}${span.fold("") { case (op, end) => op + expr(end) }}]"
      case Call(name, arg, depth) => s"$name(${expr(arg)}${depth.fold("")(n => s", $n")})"
      case Invoke(target, args) => target() + args.map(expr).mkString("(", ", ", ")")
      case Cat(args, false) => args.map(expr).mkString("{", ", ", "}")
      case Cat(args, true) => args.map(expr).mkString("{\n  ", ",\n  ", "\n}")
      case Repeat(count, arg) => s"{${atomic(count)}{${expr(arg)}}}"
      case Cast(width, arg) => s"${atomic(width)}'(${expr(arg)})"
    }
  }

  private def atomic(e: SvExpr): String = e.form match {
    case _: Atom | _: Literal | _: Call => expr(e)
    case _ => s"(${expr(e)})"
  }

  private def upper(width: SvIntExpr): String = expr(width - 1)

  private def dimensions(widths: Seq[SvIntExpr]): String = widths.map(w => s"[${upper(w)}:0]").mkString
  private def unpacked(signal: SvLeaf): String = signal.unpacked.map(n => s"[${expr(n)}]").mkString(" ")
  private def spaced(parts: String*): String = parts.filter(_.nonEmpty).mkString(" ")
  private def quote(text: String): String = '"' +: text.flatMap {
    case '\\' => "\\\\"
    case '"' => "\\\""
    case '\n' => "\\n"
    case '\r' => "\\r"
    case '\t' => "\\t"
    case c => c.toString
  } :+ '"'

  private def checks(block: SvBlock, fpv: Boolean): Iterator[SvStmt] = {
    def in(b: SvBlock): Iterator[SvStmt] = b.statements.iterator.flatMap(visit)
    def visit(stmt: SvStmt): Iterator[SvStmt] = stmt match {
      case _: Property | _: ImmediateAssert | _: Assert => Iterator.single(stmt)
      case FpvOnly(inner) if fpv => inner.iterator.flatMap(visit)
      case Process(_, _, b) => in(b)
      case Case(_, _, _, branches, default) => branches.iterator.flatMap(b => in(b._2)) ++ default.iterator.flatMap(in)
      case Loop(_, _, _, _, _, b, _) => in(b)
      case w: SvIf => w.branches.iterator.flatMap(b => in(b._3))
      case w: SvIfDef => w.branches.iterator.flatMap(b => in(b._2))
      case _ => Iterator.empty
    }
    in(block)
  }

  private def assertionMacro(name: String): String =
    s"""`ifndef ${name}_
       |  `ifdef $name
       |    `define ${name}_ (`$name)
       |  `else
       |    `define ${name}_ 1
       |  `endif
       |`endif""".stripMargin

  private def assertionMacros(checks: Iterator[SvStmt], headers: Seq[String] = Nil): Seq[String] = {
    if (!checks.exists(_.isInstanceOf[Assert])) return Nil
    val macros = Seq("PRINTF_COND", "STOP_COND").collect {
      case m if !headers.exists(_.contains(s"${m}_")) => assertionMacro(m)
    }
    if (macros.isEmpty) Nil else Seq(macros.mkString("\n"), "")
  }

  def rawSource(module: SvModule, moduleNameOverride: Option[String] = None): SvSource =
    renderSource(module, moduleNameOverride, forFormatter = false)

  private def renderSource(
    module:             SvModule,
    moduleNameOverride: Option[String],
    forFormatter:       Boolean,
    contracts:          Seq[ContractSources] = Nil,
    fpv:                Boolean = false
  ): SvSource = {
    require(!module.isInstanceOf[SvExtModule], "Cannot render an SvExtModule")
    val name = moduleNameOverride.getOrElse(module.defName)
    val params = module.parameters.toVector.map { p =>
      s"parameter ${p.dataType} ${p.name} = ${expr(p.default)}"
    }
    val ports = module.ports.toVector.map { p =>
      val widths = p match {
        case a: SvArray => Seq(a.totalWidth)
        case _ => p.packed
      }
      spaced(if (p.port.get._1) "input" else "output", "wire", dimensions(widths), p.name)
    }
    val head = s"module $name" + listing(" #(", params) + listing(" (", ports) + ";"
    val headers = module.headers.toVector.map(_.replaceAll("\\r?\\n+$", ""))
    val assertMacros = assertionMacros(checks(module.root, fpv), headers)
    def instances(group: Seq[ContractSources]): Seq[String] = if (group.isEmpty) Nil else {
      Seq("", "// Verification code", s"`ifdef ${SvExporter.enableContractMacro}") ++
        group.map(_.instance) ++ Seq("`endif")
    }
    val rtl = statements(module.root, 1, forFormatter)
    val body = if (fpv) {
      val (e2e, internal) = contracts.partition(_.e2e)
      val implementation = rtl ++ instances(internal)
      if (e2e.isEmpty) implementation else unlessBlackboxed(name, implementation) ++ instances(e2e)
    } else rtl ++ instances(contracts)
    val text = (headers ++ assertMacros ++ Seq(head) ++ body ++ Seq("endmodule")).mkString("\n") + "\n"
    SvSource(name, text)
  }

  def source(module: SvModule, contracts: Seq[ContractSources], fpv: Boolean): SvSource = {
    val raw = renderSource(module, None, forFormatter = true, contracts = contracts, fpv = fpv)
    raw.copy(text = SvFormatter.format(raw.text, raw.fileName))
  }

  private final class References(val module: SvModule with SvContract, val target: String, val fpv: Boolean) {
    val scope = module.contractBlock
    val e2e = module.isInstanceOf[SvE2EContract]
    val used = scala.collection.mutable.LinkedHashSet.empty[chisel3.internal.HasId]
    private val unproven = module.isInstanceOf[SvUnprovenContract]
    private val properties = scala.collection.mutable.Set.empty[(SvBlock, String)]

    private def markProperty(p: SvProperty): Unit = p match {
      case SvProperty.Named(block, definition) =>
        if (properties.add(block -> definition.name)) markProperty(definition.body)
      case SvProperty.UnaryProperty(_, value) => markProperty(value)
      case SvProperty.BinaryProperty(left, _, right) =>
        markProperty(left)
        markProperty(right)
      case _: SvSequence => ()
    }

    private def keepProperty(p: Property): Boolean = unproven || p.kind == "assume"

    // Discover named properties before rendering their declarations or capturing any DUT references.
    val retainedChecks = checks(scope, fpv).filter {
      case p: Property => fpv || keepProperty(p)
      case _ => true
    }.toVector
    if (!fpv) retainedChecks.foreach {
      case p: Property => markProperty(p.body)
      case _ =>
    }

    def keep(block: SvBlock, stmt: SvStmt): Boolean = stmt match {
      case p: Property => keepProperty(p)
      case d: PropertyDef => properties(block -> d.name)
      case Loop(_, _, _, _, _, b, _) => nonEmpty(b)
      case w: SvIf => w.branches.exists(b => nonEmpty(b._3))
      case w: SvIfDef => w.branches.exists(b => nonEmpty(b._2))
      case _ => true
    }

    private def nonEmpty(block: SvBlock): Boolean = block.statements.exists {
      case NewLine | _: FpvOnly => false
      case Inline(text) => text.trim.nonEmpty
      case stmt => keep(block, stmt)
    }
  }
  private val capturing = new scala.util.DynamicVariable[Option[References]](None)

  def record(block: SvBlock, id: chisel3.internal.HasId): Unit = capturing.value.foreach { refs =>
    if (block eq refs.module.root) refs.used += id
    else require(block.sees(refs.scope), "Contract cannot reference a signal local to a DUT generate block")
  }

  def recordPort(port: SvLeaf): Unit = capturing.value.foreach { refs =>
    require(refs.module.ports.contains(port), "Contract cannot reference another module's port")
    refs.used += port
  }

  def contractSources(
    module: SvModule with SvContract, target: String, name: String, fpv: Boolean
  ): Option[ContractSources] = {
    val refs = new References(module, target, fpv)
    if (!fpv && refs.retainedChecks.isEmpty) return None
    val parameters = module.parameters.toVector
    val locals = module.root.statements.collect { case l: LocalParam => l }.toVector
    val signals = module.ports.toVector ++ module.root.statements.collect {
      case Decl(signal) => signal
      case NamedWire(e) => e
    }
    def port(e: SvExpr): String = e match {
      case a: SvArray if a.flattened => spaced("input wire", dimensions(Seq(a.totalWidth)), a.name)
      case s: SvLeaf => spaced("input wire", dimensions(s.packed), s.name, unpacked(s))
      case _ => spaced("input wire", dimensions(e.widthExpr.filterNot(_.constant.contains(BigInt(1))).toSeq), expr(e))
    }

    val (body, inputs) = capturing.withValue(Some(refs)) {
      val lines = statements(module.contractBlock, 1, forFormatter = true)
      val inputs = signals.filter(refs.used.contains).map(e => expr(e) -> port(e))
      // A width can depend on earlier localparams and symbolic parameters.
      locals.reverseIterator.filter(l => refs.used.contains(l.ref)).foreach { l =>
        l.data.foreach(d => dimensions(d.packed))
        expr(l.init)
      }
      parameters.reverseIterator.filter(p => refs.used.contains(p)).foreach { p =>
        p.dataType
        expr(p.default)
      }
      (lines, inputs)
    }
    if (refs.e2e) {
      refs.used.foreach { ref =>
        require(module.ports.contains(ref) || parameters.contains(ref),
          s"SvE2EContract $name may only reference DUT ports and parameters, found ${ref.seedOpt.getOrElse("an internal signal")}")
      }
    }
    val params = parameters.filter(p => refs.used.contains(p)).map { p =>
      p.name -> s"parameter ${p.dataType} ${p.name} = ${expr(p.default)}"
    }
    val constants = locals.filter(l => refs.used.contains(l.ref)).map { l =>
      val tpe = l.data.fold("integer")(v => spaced("logic", dimensions(v.packed)))
      s"localparam $tpe ${expr(l.ref)} = ${expr(l.init)}"
    }
    val head = s"module $name" + listing(" #(", params.map(_._2) ++ constants) + listing(" (", inputs.map(_._2)) + ";"
    val macros = assertionMacros(refs.retainedChecks.iterator)
    val text = (macros ++ Seq(head) ++ body ++ Seq("endmodule")).mkString("\n") + "\n"
    def connect(key: String): String = s".$key($key)"
    val connections = if (inputs.isEmpty) " ()" else listing(" (", inputs.map(x => connect(x._1)))
    val instance = name + listing(" #(", params.map(x => connect(x._1))) + s" u_$name" + connections + ";"
    Some(ContractSources(SvSource(name, SvFormatter.formatContract(text, name + ".sv")), instance, refs.e2e))
  }

  private def expressionLine(text: String, indent: String, forFormatter: Boolean): String = {
    if (!text.contains('\n')) indent + text
    else {
      val indented = indent + text.replace("\n", "\n" + indent)
      if (forFormatter) SvFormatter.keepMultiline(indented, indent) else indented
    }
  }

  private def listing(open: String, entries: Seq[String], indent: String = "", forFormatter: Boolean = false): String =
    if (entries.isEmpty) ""
    else entries.zipWithIndex.map { case (entry, i) =>
      val comma = if (i == entries.size - 1) "" else ","
      expressionLine(entry + comma, indent + "  ", forFormatter)
    }.mkString(open + "\n", "\n", "\n" + indent + ")")

  private def statements(block: SvBlock, depth: Int, forFormatter: Boolean): Seq[String] = {
    val tab = "  " * depth
    def body(block: SvBlock): Seq[String] = statements(block, depth + 1, forFormatter)
    def line(text: String): String = expressionLine(text, tab, forFormatter)
    def verilatorGuard(lines: Seq[String], supported: Boolean): Seq[String] = {
      if (supported) lines
      else Seq("`ifndef VERILATOR") ++ lines.map(s => if (s.isEmpty) s else tab + s) ++ Seq("`endif")
    }
    def wrap(open: String, block: SvBlock): Seq[String] = Seq(line(open)) ++ body(block) ++ Seq(tab + "end")
    def renderStmt(stmt: SvStmt): Seq[String] = stmt match {
      case _: FpvOnly => Nil // FPV exports expand these before grouping guards.
      case NewLine => Seq("")
      case Decl(s) =>
        val attrs = if (s.attributes.isEmpty) Seq.empty else Seq(tab + s.attributes.map { case (key, value) =>
          s"$key = ${quote(value)}"
        }.mkString("(* ", ", ", " *)"))
        val kind = if (s.kind == "wire") "wire" else "logic"
        val decl = s match {
          case _: verif.SvInteger => spaced(if (s.kind == "wire") "wire integer" else "integer", s.name)
          case a: SvArray if a.flattened => spaced(kind, dimensions(Seq(a.totalWidth)), a.name)
          case _ => spaced(kind, dimensions(s.packed), s.name, unpacked(s))
        }
        attrs :+ line(decl + ";")
      case NamedWire(e) if e.integerResult =>
        Seq(line(s"wire integer ${expr(e)} = ${render(e.node)};"))
      case NamedWire(e) =>
        val widths = e.widthExpr.filterNot(_.constant.contains(BigInt(1))).toSeq
        val kind = if (e.signedResult) "wire signed" else "wire"
        Seq(line(spaced(kind, dimensions(widths), expr(e), "=", render(e.node)) + ";"))
      case LocalParam(ref, data, init) =>
        Seq(line(spaced("localparam", data.fold("integer")(d => spaced("logic", dimensions(d.packed))), expr(ref), "=", expr(init)) + ";"))
      case Assign(lhs, rhs, "assign") => Seq(line(s"assign ${expr(lhs)} = ${expr(rhs)};"))
      case Assign(lhs, rhs, op) => Seq(line(s"${expr(lhs)} $op ${expr(rhs)};"))
      case Process(kind, edges, block) =>
        val sensitivity = if (edges.isEmpty) "" else edges.map { e =>
          val edge = if (e.negative) "negedge" else "posedge"
          s"$edge ${expr(e.signal)}"
        }.mkString(" @(", " or ", ")")
        wrap(s"$kind$sensitivity begin", block)
      case Case(keyword, sel, prefix, branches, default) =>
        val items = branches.map { case (conds, b) => conds.map(expr).mkString(", ") -> b } ++
          default.map(b => "default" -> b)
        val rendered = items.flatMap { case (label, b) =>
          val branch = Seq(expressionLine(s"$label: begin", tab + "  ", forFormatter)) ++
            statements(b, depth + 2, forFormatter) ++ Seq(tab + "  end")
          branch
        }
        Seq(line(spaced(prefix, s"$keyword (${expr(sel)})"))) ++ rendered ++ Seq(tab + "endcase")
      case Loop(loop, start, end, step, test, block, label) =>
        val kind = if (label.isDefined) "genvar" else "integer"
        val name = loop.name
        val condition = render(Binary(test, loop, end))
        wrap(s"for ($kind $name = ${expr(start)}; $condition; $name = ${expr(step)}) begin${label.fold("")(n => s" : $n")}", block)
      case w: SvIf =>
        w.branches.toVector.zipWithIndex.flatMap { case ((cond, name, b), i) =>
          val keyword = if (i == 0) "" else "end else "
          val test = cond.fold("")(c => s"if (${expr(c)}) ")
          Seq(line(s"$keyword${test}begin${name.fold("")(n => s" : $n")}")) ++ body(b)
        } :+ (tab + "end")
      case w: SvIfDef =>
        w.branches.toVector.zipWithIndex.flatMap { case ((name, b), i) =>
          val directive = if (i != 0) "elsif" else if (w.defined) "ifdef" else "ifndef"
          Seq(name.fold("`else")(n => s"`$directive $n")) ++ statements(b, depth, forFormatter)
        } :+ "`endif"
      case i: SvInstance =>
        val child = i.module
        val parameters = child.parameters.toVector.map(p => s".${p.name}(${expr(p.instanceInput(i.portWidth))})")
        val connections = child.ports.toVector.map(p => s".${p.name}(${i.connections.get(p).fold("")(expr)})")
        val ports = if (connections.isEmpty) " ()" else listing(" (", connections, tab, forFormatter)
        Seq(tab + child.defName + listing(" #(", parameters, tab) + " " + i.name + ports + ";")
      case PropertyDef(name, value, clock, reset) =>
        val rendered = Seq(line(s"property $name;"), line(samplingEvent(clock, reset)), line(SvFormatter.propertyBody),
          line(property(value) + ";"), line("endproperty"))
        verilatorGuard(rendered, SvProperty.supportedByVerilator(value))
      case Property(kind, value, sampling, label) =>
        val prefix = label.fold("")(_ + ": ")
        def directive(header: String, lines: String*): Seq[String] =
          (Seq(header + " (", SvFormatter.propertyStart) ++ lines ++ Seq(SvFormatter.propertyEnd, ");")).map(line)
        def renderProperty(op: String): Seq[String] = {
          val concurrent = s"$prefix$op property"
          (value, sampling) match {
            case (SvProperty.Named(_, definition), _) => directive(concurrent, definition.name)
            case (_, Some((clock, reset))) =>
              directive(concurrent, samplingEvent(clock, reset), SvFormatter.propertyBody, s"(${property(value)})")
            case (_, None) => directive(s"always_comb $prefix$op final", property(value))
          }
        }
        val refs = capturing.value.get
        val rendered = if (!refs.fpv) renderProperty(if (kind == "assume") "assert" else kind)
        else if (!refs.e2e || kind == "cover") renderProperty(kind)
        else {
          val (reversed, branch) =
            if (kind == "assume") ("assert", s"`elsif DSV_ENABLE_ASSUMPTION_${refs.target}")
            else ("assume", "`else")
          Seq(s"`ifdef DSV_FPV_BLACKBOX_${refs.target}") ++ renderProperty(reversed) ++
            Seq(branch) ++ renderProperty(kind) ++ Seq("`endif")
        }
        verilatorGuard(rendered, SvProperty.supportedByVerilator(value))
      case Function(fn) =>
        def tpe(t: verif.SvFn.Type): String = spaced(t.base, dimensions(t.dimension.toSeq))
        val args = fn.inputs.map(arg => s"input ${tpe(arg.tpe)} ${arg.name}").mkString(", ")
        val header = s"function automatic ${tpe(fn.returns)} ${fn.name}($args);"
        val code = fn.code.render { e =>
          e.form match {
            case _: Atom | _: Literal | _: Select | _: Call | _: Invoke => expr(e)
            case _ => s"(${expr(e)})"
          }
        }
        Seq(line(header)) ++ code.linesIterator.map(s => if (s.isEmpty) "" else tab + "  " + s) ++ Seq(line("endfunction"))
      case Collection(ref, elem, key) =>
        val index = key.fold("$")(k => spaced("logic", dimensions(k.packed)))
        Seq(line(spaced("logic", dimensions(elem.packed), s"${expr(ref)}[$index];")))
      case InvokeStmt(call, discard) =>
        Seq(line(if (discard) s"void'(${expr(call)});" else s"${expr(call)};"))
      case Inline(text) => text.split("\n", -1).toVector.map(s => if (s.isEmpty) s else tab + s)
      case ImmediateAssert(cond) => Seq(line(s"assert (${expr(cond)});"))
      case Assert(cond, message, args) =>
        val negated = cond.form match {
          case Unary("!", inner) => expr(inner)
          case _ => render(Unary("!", cond))
        }
        val cleanMsg = message.stripSuffix("\n")
        val fmt = if (cleanMsg.isEmpty) "Assertion failed at %0t in %m\n" else s"Assertion failed at %0t in %m: $cleanMsg\n"
        val fwriteArgs = (Seq("32'h80000002", quote(fmt), "$time") ++ args.map(expr)).mkString(", ")
        Seq(
          line(s"if ($negated) begin"),
          s"$tab  if (`PRINTF_COND_) begin",
          expressionLine(s"$$fwrite($fwriteArgs);", tab + "    ", forFormatter),
          s"$tab  end",
          s"$tab  if (`STOP_COND_) begin",
          s"$tab    $$fatal;",
          s"$tab  end",
          s"${tab}end"
        )
      case Debug(task, code, message, args) =>
        val arguments = (code.map(_.toString).toSeq :+ quote(message)) ++ args.map(expr)
        Seq(line(arguments.mkString(s"$$$task(", ", ", ");")))
    }
    def expand(stmt: SvStmt): Iterator[SvStmt] = stmt match {
      case FpvOnly(inner) => inner.iterator.flatMap(expand)
      case _ => Iterator.single(stmt)
    }
    val stmts = capturing.value match {
      case Some(refs) if refs.fpv => block.statements.iterator.flatMap(expand).toVector
      case Some(refs) => block.statements.iterator.filter(refs.keep(block, _)).toVector
      case None => block.statements.toVector
    }
    val items = stmts.take(stmts.lastIndexWhere {
      case NewLine | _: FpvOnly => false
      case _ => true
    } + 1)
    def guard(index: Int): Option[String] = items.lift(index) match {
      case Some(Property(kind, _, _, _)) =>
        val refs = capturing.value.get
        if (!refs.fpv) None
        else if (!refs.e2e && kind == "assume") Some(s"`ifdef DSV_ENABLE_ASSUMPTION_${refs.target}")
        else if (refs.e2e && kind == "cover") Some(s"`ifndef DSV_FPV_BLACKBOX_${refs.target}")
        else None
      case _ => None
    }
    items.zipWithIndex.flatMap { case (stmt, index) =>
      val lines = renderStmt(stmt)
      guard(index) match {
        case None => lines
        case Some(directive) =>
          val start = if (guard(index - 1).contains(directive)) Nil else Seq(directive)
          val end = if (guard(index + 1).contains(directive)) Nil else Seq("`endif")
          start ++ lines ++ end
      }
    }
  }
}
