// SPDX-License-Identifier: Apache-2.0

package chisel3.internal.plugin

import scala.tools.nsc.{Global, Phase}
import scala.tools.nsc.plugins.PluginComponent
import scala.tools.nsc.transform.TypingTransformers

/** Register constructor parameters, preserve layout and generate export factories. */
private[plugin] class DsvComponent(val global: Global, arguments: ChiselPluginArguments)
    extends PluginComponent
    with TypingTransformers {
  import global._

  val runsAfter = List("typer")
  val phaseName = "chiselDSV"

  private lazy val svModuleTpe = rootMirror.staticClass("chisel3.dsv.SvModule").toType
  private def isSvModule(tree: ClassDef): Boolean =
    tree.symbol.fullName != "chisel3.dsv.SvModule" && tree.symbol.tpe <:< svModuleTpe

  def newPhase(prev: Phase): Phase = new StdPhase(prev) {
    def apply(unit: CompilationUnit): Unit = {
      if (ChiselPlugin.runComponent(global, arguments)(unit)) {
        unit.body = new ParamTransformer(unit).transform(unit.body)
        unit.body = new LayoutTransformer(unit).transform(unit.body)
        unit.body = new FactoryGenerator(unit).transform(unit.body)
      }
    }
  }

  private class ParamTransformer(unit: CompilationUnit) extends TypingTransformer(unit) {
    private val intParam = rootMirror.staticClass("chisel3.dsv.SvIntParam")
    private val boolParam = rootMirror.staticClass("chisel3.dsv.SvBoolParam")
    private val bitsParam = rootMirror.staticClass("chisel3.dsv.SvBitsParam")

    override def transformStats(stats: List[Tree], exprOwner: Symbol): List[Tree] =
      super.transformStats(stats.mapConserve {
        case cls: ClassDef => registerParams(cls, stats)
        case tree => tree
      }, exprOwner)

    private def registerParams(cls: ClassDef, siblings: List[Tree]): ClassDef = {
      val template = cls.impl
      val paramss = template.body.collectFirst {
        case ctor: DefDef if ctor.symbol.isPrimaryConstructor => ctor.vparamss
      }.getOrElse(Nil)
      // Check the base types so Null and Nothing don't count as parameter declarations.
      val params = paramss.flatten.zipWithIndex.collect {
        case (p, i) if p.symbol.info.baseType(intParam) != NoType => (p, i + 1, TermName("integer"))
        case (p, i) if p.symbol.info.baseType(boolParam) != NoType => (p, i + 1, TermName("bool"))
        case (p, i) if p.symbol.info.baseType(bitsParam) != NoType => (p, i + 1, TermName("bits"))
      }
      // The sealed SvBitsParam's own registration wrapper takes the raw argument and default.
      if (params.isEmpty || cls.symbol.info.baseType(bitsParam) != NoType) return cls
      if (!isSvModule(cls)) {
        reporter.error(cls.pos,
          "SvIntParam, SvBoolParam, and SvBitsParam constructor parameters require an SvModule subclass")
        return cls
      }
      if (cls.mods.hasFlag(Flag.CASE)) {
        reporter.error(cls.pos, "SV parameters are not supported on case classes")
        return cls
      }

      val accessors = template.body.collect {
        case v: ValDef if v.symbol.isParamAccessor => v.name.getterName -> v
      }.toMap
      var invalid = false
      for ((p, _, _) <- params) {
        def reject(reason: String): Unit = {
          reporter.error(p.pos, s"SV parameter ${p.name} $reason")
          invalid = true
        }
        if (!p.symbol.hasFlag(Flag.DEFAULTPARAM)) reject("must have a default value")
        if (accessors.get(p.name).exists(_.symbol.isMutable)) reject("cannot be a var")
        val decl = cls.symbol.info.decl(p.name)
        if (decl.hasFlag(Flag.OVERRIDE) || decl.allOverriddenSymbols.nonEmpty) reject("cannot be an override")
      }
      if (invalid) return cls

      // Local companions live in the enclosing block, outside the owner's member scope.
      val companion = siblings.collectFirst {
        case obj: ModuleDef if obj.name == cls.name.toTermName => obj.symbol
      }.getOrElse(cls.symbol.companion)
      val fields = scala.collection.mutable.Map.empty[Symbol, Symbol]
      def ref(param: Symbol): Tree = {
        // A template initializer cannot capture a constructor-local Ident. Constructors
        // lowers this parameter-accessor select to the raw argument when moving it into <init>.
        val field = fields.getOrElse(param, cls.symbol.newValue(param.name.toTermName, param.pos,
          Flag.PRIVATE | Flag.LOCAL | Flag.PARAMACCESSOR).setInfo(param.info))
        gen.mkAttributedSelect(gen.mkAttributedThis(cls.symbol), field)
      }

      val registrations = params.map { case (p, index, method) =>
        val getter = Select(gen.mkAttributedRef(companion), nme.defaultGetterName(nme.CONSTRUCTOR, index))
        val earlier = paramss.takeWhile(!_.contains(p))
        val default = earlier.foldLeft[Tree](getter) { (fun, ps) => Apply(fun, ps.map(a => ref(a.symbol))) }
        val name = p.name.decodedName.toString
        val call = q"_root_.chisel3.dsv.SvParameters.$method(${ref(p.symbol)}, $default, _root_.scala.Some($name))"
        val rhs = localTyper.typed(atPos(p.pos.focus)(call))
        val field = accessors.get(p.name) match {
          case Some(v) =>
            // Keep Chisel's naming pass from wrapping the raw argument in a by-name closure.
            val getter = v.symbol.getterIn(cls.symbol)
            if (getter != NoSymbol) getter.resetFlag(Flag.PARAMACCESSOR)
            v.symbol.resetFlag(Flag.PARAMACCESSOR).setFlag(Flag.SYNTHETIC)
            treeCopy.ValDef(v, (v.mods &~ Flag.PARAMACCESSOR) | Flag.SYNTHETIC, v.name, v.tpt, rhs)
          case None =>
            val sym = cls.symbol.newValue(unit.freshTermName("dsvParam$"), p.pos.focus,
              Flag.PRIVATE | Flag.LOCAL | Flag.SYNTHETIC).setInfo(p.symbol.info)
            cls.symbol.info.decls.enter(sym)
            localTyper.typed(ValDef(sym, rhs)).asInstanceOf[ValDef]
        }
        fields(p.symbol) = field.symbol
        field.setPos(NoPosition)
      }

      // Only rewrite user code. The super call and registration arguments need the original inputs.
      val rewrite = new Transformer {
        override def transform(tree: Tree): Tree = tree match {
          case id: Ident if fields.contains(id.symbol) => ref(id.symbol).setPos(id.pos)
          case _ => super.transform(tree)
        }
      }
      val initialized = fields.values.toSet
      val body = template.body.filterNot(t => initialized.contains(t.symbol)).map {
        case ctor: DefDef if ctor.name == nme.CONSTRUCTOR => ctor
        case stat => rewrite.transform(stat)
      }
      val impl = treeCopy.Template(template, template.parents, template.self, registrations ++ body)
      treeCopy.ClassDef(cls, cls.mods, cls.name, cls.tparams, impl)
    }
  }

  /** Inserts explicit DSV blank-line statements wherever the source contains a blank line. */
  private class LayoutTransformer(unit: CompilationUnit) extends TypingTransformer(unit) {
    private val content = unit.source.content
    private val svExtModuleTpe = rootMirror.staticClass("chisel3.dsv.SvExtModule").toType
    private var insideSvModule = false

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
      // External declarations have no rendered body and must not acquire statements.
      case module: ClassDef if isSvModule(module) && !(module.symbol.tpe <:< svExtModuleTpe) =>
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
      val isExport = markers.contains("chisel3.dsv.SvExport")
      val e2e = markers.contains("chisel3.dsv.SvE2EContract")
      val unproven = markers.contains("chisel3.dsv.SvUnprovenContract")
      val contract = markers.contains("chisel3.dsv.SvContract") || e2e || unproven
      val fpvTarget = module.impl.parents.tail.exists { parent =>
        parent.tpe.baseClasses.exists(_.fullName == "chisel3.dsv.SvFpvTarget")
      }
      if (!isExport && !contract && !fpvTarget) return None
      if (unproven && e2e) {
        reporter.error(module.pos, "SvUnprovenContract cannot be combined with SvE2EContract")
        return None
      }
      if (fpvTarget && (isExport || contract)) {
        reporter.error(module.pos,
          "SvFpvTarget cannot be combined with SvExport, SvContract, SvE2EContract or SvUnprovenContract")
        return None
      }
      if (fpvTarget && module.symbol.superClass.fullName == "chisel3.dsv.SvModule") {
        reporter.error(module.pos, "SvFpvTarget must extend a DUT class instead of SvModule directly")
        return None
      }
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
      val suffix =
        if (fpvTarget) "DsvFpvTargetFactory"
        else if (contract) "DsvContractFactory"
        else "DsvExportFactory"
      val factoryName = TypeName(name.toString + suffix)
      val exportedName = if (contract || fpvTarget) name.toString else module.impl.body.collectFirst {
        case d: DefDef if d.name.toString == "desiredName" =>
          d.rhs match {
            case Literal(Constant(value: String)) => value
            case _ =>
              reporter.error(d.pos, "Exported DSV desiredName must be a string literal")
              name.toString
          }
      }.getOrElse(name.toString)
      val target = if (contract || fpvTarget) TypeTree(module.symbol.superClass.tpe) else TypeTree(module.symbol.tpe)
      // Select the primary constructor before the typer supplies defaults for each list.
      val instance = New(TypeTree(module.symbol.tpe)).setType(module.symbol.tpe)
      val primary = gen.mkAttributedSelect(instance, constructor.get.symbol)
      val create = args.foldLeft[Tree](primary) { (fun, _) => Apply(fun, Nil) }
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
