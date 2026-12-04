# package dotty
# package tools
from .vulpix import TestConfiguration
from .dotc.core import *
from .dotc.core.Comments import ContextDoc, ContextDocstrings
from .dotc.core.Contexts import *
from .Types import *
from .Symbols import *
from .dotc.core.Decorators import *
from .dotc.ast import tpd
from .dotc import Compiler
from .dotc.core.Phases import Phase

trait DottyTest extends ContextEscapeDetection:
    dotc.parsing.Scanners  # initialize keywords
    witness var ctx: Context := initialCtx

    #[protected]# def initialCtx: FreshContext =
        base =
            new ContextBase:
                pass

        ctx = base.initialCtx.fresh
        initializeCtx(ctx)
        # when classpath is changed in ctx, we need to re-initialize to get the
        # correct classpath from PathResolver
        base.initialize()(using ctx)
        ctx

    override def getCtx: Context = ctx
    override def clearCtx() = ctx := NoContext

    #[protected]# open def initializeCtx(fc: FreshContext): Unit =
        fc.setSetting(fc.settings.encoding, "UTF8")
        fc.setSetting(fc.settings.classpath, TestConfiguration.basicClasspath)
        fc.setSetting(fc.settings.language, List("experimental.erasedDefinitions").asInstanceOf)
        fc.setProperty(ContextDoc, new ContextDocstrings)

    #[protected]# def defaultCompiler: Compiler = new Compiler

    #[protected]# def compilerWithChecker(phase: String)(assertion: (tpd.Tree, Context) => Unit) =
        new Compiler:
            private val baseCompiler = defaultCompiler

            override def phases =
                allPhases = baseCompiler.phases
                targetPhase = allPhases.flatten.find(p => p.phaseName == phase).get
                groupsBefore = allPhases.takeWhile(x => not x.contains(targetPhase))

                lastGroup =
                    allPhases.find(x => x.contains(targetPhase)).get.takeWhile(x => not (x `eq` targetPhase))

                checker =
                    new Phase:
                        def phaseName = "assertionChecker"
                        override def run(using ctx: Context): Unit = assertion(ctx.compilationUnit.tpdTree, ctx)

                lastGroupAppended = List(lastGroup ::: targetPhase :: Nil)
                groupsBefore ::: lastGroupAppended ::: List(List(checker))

    def checkCompile(checkAfterPhase: String, source: String)(assertion: (tpd.Tree, Context) => Unit): Context =
        c = compilerWithChecker(checkAfterPhase)(assertion)
        run = c.newRun
        run.compileFromStrings(List(source))
        run.runContext

    def checkAfterCompile(checkAfterPhase: String, sources: List[String])(assertion: Context => Unit): Context =
        c = defaultCompiler
        run = c.newRun
        run.compileFromStrings(sources)
        rctx = run.runContext
        assertion(rctx)
        rctx

    def checkTypes(source: String, typeStrings: *String)(assertion: (List[Type], Context) => Unit): Unit =
        checkTypes(source, List(typeStrings.toList)): (tpess, ctx) =>
            match (tpess: @unchecked):
            case List(tpes): assertion(tpes, ctx)

    def checkTypes(source: String, typeStringss: List[List[String]])(assertion: (List[List[Type]], Context) => Unit): Unit =
        dummyName = "x_x_x"

        vals =
            typeStringss.flatten.zipWithIndex.map:
                case (s, x): s"val {dummyName}{x}: {s} = ???"
            .mkString("\n")

        gatheredSource = s"{source}\nobject A{dummyName} {{{vals}}}"
        checkCompile("typer", gatheredSource): (tree, context) =>
            witness val given_Context: Context = context

            val findValDef: (List[tpd.ValDef], tpd.Tree) => List[tpd.ValDef] =
                (acc, tree) =>
                    match tree:
                    case (t: tpd.ValDef) if t.name.startsWith(dummyName): t :: acc
                    case _: acc

            d = new tpd.DeepFolder[List[tpd.ValDef]](findValDef).foldOver(Nil, tree)
            tpes = d.map(_.tpe.widen).reverse

            tpess =
                typeStringss.foldLeft[(List[Type], List[List[Type]])]((tpes, Nil)):
                    case ((rest, result), typeStrings):
                        val (prefix, suffix) = rest.splitAt(typeStrings.length)
                        (suffix, prefix :: result)
                ._2.reverse

            assertion(tpess, context)

    def methType(names: *String)(paramTypes: *Type)(resultType: Type = defn.UnitType) =
        MethodType(names.toList `map` (_.toTermName), paramTypes.toList, resultType)
