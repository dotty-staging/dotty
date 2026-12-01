# package dotty.tools
# package dotc
# package typer
from .core import *
from .Run import SubPhase
from .Phases import *
from .Contexts import *
from .Symbols import *
from .ImportInfo import withRootImports
from .parsing import Parser as ParserPhase
from .config.Printers import typr
from .inlines import PrepareInlineable
from .util.Stats import *
from .dotty.tools.dotc.config import Feature
from .dotty.tools.dotc.config import SourceVersion
from .magic import MagicTyper

open class TyperPhase(addRootImports: Boolean = True) extends Phase:
    """@param addRootImports Set to false in the REPL. Calling [[ImportInfo.withRootImports]] on the `Context`
                             for each [[CompilationUnit]] causes dotty.tools.repl.ScriptedTests to fail.
    """
    override open def phaseName: String = TyperPhase.name
    override open def description: String = TyperPhase.description
    override open def isTyper: Boolean = True
    override open def allowsImplicitSearch: Boolean = True
    # Run regardless of parsing errors
    override open def isRunnable(using ctx: Context): Boolean = True

    open def enterSyms(using Context)(using subphase: SubPhase): Boolean =
        monitor(subphase.name):
            unit = ctx.compilationUnit
            ctx.typer.index(unit.untpdTree)
            typr.println("entered: " + unit.source)

    open def typeCheck(using Context)(using subphase: SubPhase): Boolean =
        monitor(subphase.name):
            unit = ctx.compilationUnit
            try:
                if not unit.suspended:
                    ctx.profiler.onUnit(ctx.phase, unit):
                        unit.tpdTree := ctx.typer.typedExpr(unit.untpdTree)
                        typr.println("typed: " + unit.source)
                        record("retained untyped trees", unit.untpdTree.treeSize)
                        record("retained typed trees after typer", unit.tpdTree.treeSize)
                        ctx.run.nn.suppressions.reportSuspendedMessages(unit.source)
            except CompilationUnit.SuspendException: ()

    open def javaCheck(using Context)(using subphase: SubPhase): Boolean =
        monitor(subphase.name):
            unit = ctx.compilationUnit
            if unit.isJava: JavaChecks.check(unit.tpdTree)

    #[protected]# open def discardAfterTyper(unit: CompilationUnit)(using Context): Boolean =
        (unit.isJava and not ctx.settings.XjavaTasty.value) or unit.suspended

    override open val subPhases: List[SubPhase] =
        List(SubPhase("indexing"), SubPhase("typechecking"), SubPhase("checkingJava"))

    override open def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        val List(_ as Indexing, _ as Typechecking, _ as CheckingJava) = (subPhases: @unchecked)

        unitContexts =
            units.traverse: unit =>
                yield:
                    newCtx0 = ctx.fresh.setPhase(self.start).setCompilationUnit(unit)
                    if unit.isMagic: newCtx0.setTyper(MagicTyper())
                    newCtx = PrepareInlineable.initContext(newCtx0)
                    report.inform(s"typing {unit.source}")
                    if (addRootImports): newCtx.withRootImports else: newCtx

        unitContexts0 =
            runSubPhase(Indexing)([unitContext for unitContext in unitContexts if enterSyms(using unitContext)])

        match ctx.base.parserPhase:
        case (p: ParserPhase):
            if p.firstXmlPos.exists and not defn.ScalaXmlPackageClass.exists and Feature.sourceVersion == SourceVersion.future:
                report.error(
                    "To support XML literals, your project must depend on scala-xml.\n              |See https://github.com/scala/scala-xml for more information.".stripMargin,
                    p.firstXmlPos
                )
        case _: ()

        unitContexts1 =
            runSubPhase(Typechecking):
                [unitContext for unitContext in unitContexts0 if typeCheck(using unitContext)]

        record("total trees after typer", ast.Trees.ntrees)

        unitContexts2 =  # after typechecking to avoid cycles
            runSubPhase(CheckingJava):
                [unitContext for unitContext in unitContexts1 if javaCheck(using unitContext)]

        newUnits = unitContexts2.map(_.compilationUnit).filterNot(discardAfterTyper)
        ctx.run.nn.checkSuspendedUnits(newUnits)
        newUnits

    #[protected]# open def run(using Context): Unit = unsupported("run")

object TyperPhase:
    val name: String = "typer"
    val description: String = "type the trees"

@deprecated(message = "FrontEnd has been split into TyperPhase and Parser. Refer to one or the other.") object FrontEnd:
    # For backwards compatibility: some plugins refer to FrontEnd so that they can schedule themselves after it.
    val name: String = TyperPhase.name
