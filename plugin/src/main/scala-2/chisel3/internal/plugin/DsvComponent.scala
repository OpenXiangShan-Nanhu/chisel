// SPDX-License-Identifier: Apache-2.0

package chisel3.internal.plugin

import scala.tools.nsc.{Global, Phase}
import scala.tools.nsc.plugins.PluginComponent
import scala.tools.nsc.transform.TypingTransformers

/** Generate factories for classes directly marked as templates or contracts. */
private[plugin] class DsvComponent(val global: Global, arguments: ChiselPluginArguments)
    extends PluginComponent
    with TypingTransformers {
  import global._

  val runsAfter = List("typer")
  val phaseName = "chiselDSV"

  def newPhase(prev: Phase): Phase = new StdPhase(prev) {
    def apply(unit: CompilationUnit): Unit = {
      if (ChiselPlugin.runComponent(global, arguments)(unit)) {
        unit.body = new LayoutTransformer(unit).transform(unit.body)
        unit.body = new FactoryGenerator(unit).transform(unit.body)
      }
    }
  }

  /** Inserts explicit DSV blank-line statements wherever the source contains a blank line. */
  private class LayoutTransformer(unit: CompilationUnit) extends TypingTransformer(unit) {
    private val content = unit.source.content
    private val svModuleTpe = global.rootMirror.staticClass("chisel3.dsv.SvModule").toType
    private var insideSvModule = false

    private def isSvModule(tree: ClassDef): Boolean =
      tree.symbol.fullName != "chisel3.dsv.SvModule" && tree.symbol.tpe <:< svModuleTpe

    private def calledSymbol(tree: Tree): Symbol = tree match {
      case Apply(fun, _) => calledSymbol(fun)
      case TypeApply(fun, _) => calledSymbol(fun)
      case _ => tree.symbol
    }

    private def isSvIoCall(tree: Tree): Boolean = {
      val symbol = calledSymbol(tree)
      symbol != NoSymbol && Set("SvIO", "SvFlatIO").contains(symbol.name.toString)
    }

    private def containsSvIo(tree: Tree): Boolean = {
      if (tree.pos.isDefined) {
        val start = tree.pos.start
        val end = tree.pos.end
        if (start >= 0 && end >= start && end <= content.length) {
          val source = content.slice(start, end).mkString
          if (source.contains("SvIO(") || source.contains("SvFlatIO(")) return true
        }
      }
      var found = false
      new Traverser {
        override def traverse(current: Tree): Unit = {
          if (!found) {
            if (current.isInstanceOf[Apply] && isSvIoCall(current)) found = true
            else super.traverse(current)
          }
        }
      }.traverse(tree)
      found
    }

    private def hasBlankLine(left: Tree, right: Tree): Boolean = {
      if (!left.pos.isDefined || !right.pos.isDefined) false
      else {
        val start = left.pos.end
        val end = right.pos.start
        if (start < 0 || end <= start || end > content.length) false
        else {
          var i = start
          var sawLineBreak = false
          var onlyWhitespace = true
          while (i < end) {
            content(i) match {
              case '\r' if i + 1 < end && content(i + 1) == '\n' =>
                if (sawLineBreak && onlyWhitespace) return true
                sawLineBreak = true
                onlyWhitespace = true
                i += 1
              case '\n' | '\r' =>
                if (sawLineBreak && onlyWhitespace) return true
                sawLineBreak = true
                onlyWhitespace = true
              case c if !c.isWhitespace => onlyWhitespace = false
              case _ =>
            }
            i += 1
          }
          false
        }
      }
    }

    private def newLine(pos: Position): Tree = {
      val tree = atPos(pos.focus)(q"_root_.chisel3.dsv.SvNewLine()")
      localTyper.typed(tree)
    }

    private def instrument(stats: List[Tree]): List[Tree] = stats match {
      case Nil => Nil
      case head :: tail =>
        tail.foldLeft(List(head)) { (out, next) =>
          if (hasBlankLine(out.last, next)) out :+ newLine(next.pos.focus) :+ next else out :+ next
        }
    }

    override def transform(tree: Tree): Tree = tree match {
      case module: ClassDef if isSvModule(module) =>
        val previous = insideSvModule
        insideSvModule = true
        try super.transform(tree)
        finally insideSvModule = previous
      case nested: ClassDef if insideSvModule =>
        val previous = insideSvModule
        insideSvModule = false
        try super.transform(nested)
        finally insideSvModule = previous
      case apply: Apply if insideSvModule && isSvIoCall(apply) =>
        val previous = insideSvModule
        insideSvModule = false
        try super.transform(apply)
        finally insideSvModule = previous
      case value: ValDef if insideSvModule && containsSvIo(value.rhs) =>
        val previous = insideSvModule
        insideSvModule = false
        try super.transform(value)
        finally insideSvModule = previous
      case block @ Block(stats, expr) =>
        if (!insideSvModule) super.transform(tree)
        else {
          val transformed = instrument((stats :+ expr).map(transform))
          treeCopy.Block(block, transformed.init, transformed.last)
        }
      case template @ Template(parents, self, body) =>
        val transformedBody = body.map(transform)
        val bodyWithLayout = if (insideSvModule) instrument(transformedBody) else transformedBody
        treeCopy.Template(template, parents.map(transform), self, bodyWithLayout)
      case _ => super.transform(tree)
    }
  }

  private class FactoryGenerator(unit: CompilationUnit) extends Transformer {
    private def factory(module: ClassDef): Option[Tree] = {
      val markers = module.impl.parents.map(_.tpe.typeSymbol.fullName)
      val contract = markers.contains("chisel3.dsv.SvContract")
      if (!contract && !markers.contains("chisel3.dsv.SvExport")) return None
      val constructor = module.impl.body.collectFirst {
        case ctor: DefDef if ctor.symbol.isPrimaryConstructor => ctor
      }
      if (constructor.isEmpty || module.mods.hasFlag(Flag.ABSTRACT) || module.tparams.nonEmpty) {
        reporter.error(module.pos, "DSV exports require a concrete top-level class without type parameters")
        return None
      }
      val args = constructor.get.vparamss
      if (args.flatten.exists(p => !p.symbol.hasFlag(Flag.DEFAULTPARAM))) {
        reporter.error(module.pos, "DSV export constructor parameters must have default values")
        return None
      }
      val name = module.name
      val suffix = if (contract) "DsvContractFactory" else "DsvExportFactory"
      val factoryName = TypeName(name.toString + suffix)
      val exportedName = if (contract) name.toString else module.impl.body.collectFirst {
        case d: DefDef if d.name.toString == "desiredName" =>
          d.rhs match {
            case Literal(Constant(value: String)) => value
            case _ =>
              reporter.error(d.pos, "Exported DSV desiredName must be a string literal")
              name.toString
          }
      }.getOrElse(name.toString.stripSuffix("Impl"))
      val target = if (contract) TypeTree(module.symbol.superClass.tpe) else TypeTree(module.symbol.tpe)
      // An auxiliary constructor with an empty first list can shadow the defaulted primary one.
      val overloaded = module.impl.body.count {
        case d: DefDef => d.name == nme.CONSTRUCTOR
        case _ => false
      } > 1
      val supplied = if (overloaded && args.headOption.exists(_.nonEmpty)) {
        val defaults = args.head.indices.map { i =>
          Select(gen.mkAttributedRef(module.symbol.companion), nme.defaultGetterName(nme.CONSTRUCTOR, i + 1))
        }.toList
        defaults :: List.fill(args.length - 1)(Nil)
      } else List.fill(args.length)(Nil)
      val create = New(TypeTree(module.symbol.tpe), supplied)
      val generated = q"""
        final class $factoryName extends chisel3.dsv.SvModuleFactory {
          override def create(): chisel3.dsv.SvModule = $create
          override def moduleName: java.lang.String = $exportedName
          override def targetClass: java.lang.String = classOf[$target].getName
        }
      """
      val owner = module.symbol.owner
      val context = analyzer.rootContext(unit).make(module, owner, owner.info.decls)
      val named = atPos(module.pos.focus)(generated)
      analyzer.newNamer(context).enterSym(named)
      Some(analyzer.newTyper(context).typed(named))
    }

    override def transform(tree: Tree): Tree = tree match {
      case p: PackageDef =>
        treeCopy.PackageDef(p, p.pid, p.stats.flatMap {
          case c: ClassDef if !c.mods.hasFlag(Flag.TRAIT) => c :: factory(c).toList
          case nested: PackageDef => List(transform(nested))
          case other => List(other)
        })
      case _ => tree
    }
  }
}
