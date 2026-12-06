// SPDX-License-Identifier: Apache-2.0

package chisel3.dsv

import SvExpr._
import SvStmt._

private[dsv] object SvRenderer {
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

  private def render(n: Node): String = {
    def operand(e: SvExpr, threshold: Int): String = {
      val node = e.form
      val text = render(node)
      if (precedence(node) < threshold) s"($text)" else text
    }
    n match {
      case Atom(text) => text()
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
      case Call(name, arg) => s"$name(${expr(arg)})"
      case Cat(args, false) => args.map(expr).mkString("{", ", ", "}")
      case Cat(args, true) => args.map(expr).mkString("{\n  ", ",\n  ", "\n}")
      case Repeat(count, arg) => s"{${atomic(count)}{${expr(arg)}}}"
      case Cast(width, arg) => s"${atomic(width)}'(${expr(arg)})"
    }
  }

  private def atomic(e: SvExpr): String = e.form match {
    case _: Atom | _: Call => expr(e)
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

  private def isBlock(stmt: SvStmt): Boolean = stmt match {
    case _: Process | _: Case | _: Loop | _: SvIf | _: SvIfDef | _: SvInstance | _: Assert => true
    case _ => false
  }

  private def hasAssert(block: SvBlock): Boolean = block.statements.exists {
    case _: Assert => true
    case Process(_, _, b) => hasAssert(b)
    case Case(_, _, _, branches, default) => branches.exists(b => hasAssert(b._2)) || default.exists(hasAssert)
    case Loop(_, _, _, _, _, b, _) => hasAssert(b)
    case w: SvIf => w.branches.exists(b => hasAssert(b._3))
    case w: SvIfDef => w.branches.exists(b => hasAssert(b._2))
    case _ => false
  }

  private def assertionMacro(name: String): String =
    s"""`ifndef ${name}_
       |  `ifdef $name
       |    `define ${name}_ (`$name)
       |  `else
       |    `define ${name}_ 1
       |  `endif
       |`endif""".stripMargin

  private def group(stmt: SvStmt): String = stmt match {
    case _: LocalParam => "param"
    case Decl(s) =>
      if (s.kind != "wire") "logic"
      else if (s.unpacked.nonEmpty) "wire_array"
      else "wire"
    case _: NamedWire => "wire"
    case _: Assign => "assign"
    case _: Assert | _: Debug => "debug"
    case _: Inline => "inline"
    case other => other.getClass.getSimpleName
  }

  def rawSource(module: SvModule, moduleNameOverride: Option[String] = None): SvSource =
    renderSource(module, moduleNameOverride, forFormatter = false)

  private def renderSource(module: SvModule, moduleNameOverride: Option[String], forFormatter: Boolean): SvSource = {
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
    val assertMacros = if (!hasAssert(module.root)) Vector.empty else {
      val macros = Seq("PRINTF_COND", "STOP_COND").collect {
        case m if !headers.exists(_.contains(s"${m}_")) => assertionMacro(m)
      }
      if (macros.isEmpty) Vector.empty else Vector(macros.mkString("\n"), "")
    }
    val body = statements(module.root, 1, forFormatter)
    val text = (headers ++ assertMacros ++ Seq(head) ++ body ++ Seq("endmodule")).mkString("\n") + "\n"
    SvSource(name, text)
  }

  def source(module: SvModule, moduleNameOverride: Option[String] = None): SvSource = {
    val raw = renderSource(module, moduleNameOverride, forFormatter = true)
    raw.copy(text = SvFormatter.format(raw.text, raw.fileName))
  }

  // Only multiline concatenations introduce newlines in generated expressions.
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
    def wrap(open: String, block: SvBlock): Seq[String] = Seq(line(open)) ++ body(block) ++ Seq(tab + "end")
    def renderStmt(stmt: SvStmt): Seq[String] = stmt match {
      case Decl(s) =>
        val attrs = if (s.attributes.isEmpty) Seq.empty else Seq(tab + s.attributes.map { case (key, value) =>
          s"$key = ${quote(value)}"
        }.mkString("(* ", ", ", " *)"))
        attrs :+ line(spaced(if (s.kind == "wire") "wire" else "logic", dimensions(s.packed), s.name, unpacked(s)) + ";")
      case NamedWire(e) =>
        val widths = e.widthExpr.filterNot(_.constant.contains(BigInt(1))).toSeq
        Seq(line(spaced("wire", dimensions(widths), expr(e), "=", render(e.node)) + ";"))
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
        val rendered = items.zipWithIndex.flatMap { case ((label, b), index) =>
          val branch = Seq(expressionLine(s"$label: begin", tab + "  ", forFormatter)) ++
            statements(b, depth + 2, forFormatter) ++ Seq(tab + "  end")
          if (index == 0) branch else "" +: branch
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
        val parameters = child.parameters.toVector.map(p => s".${p.name}(${expr(p.input)})")
        val connections = child.ports.toVector.map(p => s".${p.name}(${i.connections.get(p).fold("")(expr)})")
        val ports = if (connections.isEmpty) " ()" else listing(" (", connections, tab, forFormatter)
        Seq(tab + child.defName + listing(" #(", parameters, tab) + " " + i.name + ports + ";")
      case Inline(text) => text.split("\n", -1).toVector.map(s => if (s.isEmpty) s else tab + s)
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
    val items = block.statements.toVector
    items.zipWithIndex.flatMap { case (stmt, index) =>
      val rendered = renderStmt(stmt)
      if (index == 0) rendered
      else {
        val prev = items(index - 1)
        val separate = isBlock(prev) || isBlock(stmt) || group(prev) != group(stmt)
        if (separate) "" +: rendered else rendered
      }
    }
  }
}

