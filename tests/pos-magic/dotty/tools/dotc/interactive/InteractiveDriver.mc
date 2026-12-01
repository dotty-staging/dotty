# package dotty.tools
# package dotc
# package interactive
from java.net import URI
from scala.collection import *
from .dotty.tools.dotc.sbt.interfaces import ProgressCallback
from .ast import Trees, tpd
from .config import *
from .core import *
from .core.Decorators import *
from .Contexts import *
from .Names import *
from .NameOps import *
from .Symbols import *
from .SymDenotations import *
from .Trees import *
from .Types import *
from .reporting import *
from .util import *

private class InteractiveContextBase(sourcePackage: CachedLogicalPackage) extends ContextBase:
    override #[protected]# def newPlatform(using Context): Platform =
        if (settings.scalajs.value): new SJSPlatform(sourcePackage.value)
        else: new JavaPlatform(sourcePackage.value)

# Assumes the context does not change; only use if this is true!
open class CachedLogicalPackage(extractor: Context ?=> Option[LogicalPackage]):
    private var cached: Option[LogicalPackage] | Null := None
    open def value(using Context): Option[LogicalPackage] = initialize(cached, cached := _, extractor)

object CachedLogicalPackage:
    val none: CachedLogicalPackage = CachedLogicalPackage(_ ?=> `None`)

open class InteractiveDriver(open val settings: List[String], logicalRootPackage: CachedLogicalPackage) extends Driver:
    """ A Driver subclass designed to be used from IDEs"""
    from .tpd import *

    override #[protected]# open def initCtx: Context =
        new InteractiveContextBase(logicalRootPackage).initialCtx

    override open def sourcesRequired: Boolean = False

    private val myProgressCallback: ProgressCallback =
        new ProgressCallback:
            override def isCancelled(): Boolean = Thread.interrupted()

    private val myInitCtx: Context =
        rootCtx = initCtx.fresh.addMode(Mode.ReadPositions).addMode(Mode.Interactive)
        rootCtx.setSetting(rootCtx.settings.YretainTrees, True)
        rootCtx.setSetting(rootCtx.settings.XcookComments, True)
        rootCtx.setSetting(rootCtx.settings.XreadComments, True)

        ctx =
            match setup(settings.toArray, rootCtx):
            case Some((_, ctx)): ctx
            case `None`: rootCtx

        ctx.initialize()(using ctx)
        ctx

    private var myCtx: Context := myInitCtx
    open def currentCtx: Context = myCtx
    private val compiler: Compiler = new InteractiveCompiler
    private val myOpenedFiles = (new mutable.LinkedHashMap[URI, SourceFile]).withDefaultValue(NoSource)
    open def openedFiles: Map[URI, SourceFile] = myOpenedFiles
    private val myOpenedTrees = (new mutable.LinkedHashMap[URI, List[SourceTree]]).withDefaultValue(Nil)
    open def openedTrees: Map[URI, List[SourceTree]] = myOpenedTrees
    private val myCompilationUnits = new mutable.LinkedHashMap[URI, CompilationUnit]
    open def compilationUnits: Map[URI, CompilationUnit] = myCompilationUnits
    initialize()

    open def run(uri: URI, sourceCode: String): List[Diagnostic] =
        run(uri, SourceFile.virtual(uri, sourceCode))

    open def run(uri: URI, source: SourceFile): List[Diagnostic] =
        from .typer.ImportInfo import *
        previousCtx = myCtx
        try:
            reporter =
                class _anonymous_ extends StoreReporter(None), UniqueMessagePositions, HideNonSensicalMessages
                _anonymous_()

            run =
                compiler.newRun(using myInitCtx.fresh.setReporter(reporter).setProgressCallback(myProgressCallback))

            myCtx := run.runContext.withRootImports
            witness val given_Context: Context = myCtx
            myOpenedFiles(uri) := source
            run.compileSources(List(source))
            run.printSummary()
            ctxRun = ctx.run.nn
            unit = if ctxRun.units.nonEmpty: ctxRun.units.head else: ctxRun.suspendedUnits.head
            t = unit.tpdTree
            cleanup(t)
            myOpenedTrees(uri) := topLevelTrees(t, source)
            myCompilationUnits(uri) := unit
            myCtx := myCtx.fresh.setPhase(myInitCtx.base.typerPhase)
            reporter.removeBufferedMessages
        except FatalError as ex:
            myCtx := previousCtx
            close(uri)
            Nil

    open def close(uri: URI): Unit =
        myOpenedFiles.remove(uri)
        myOpenedTrees.remove(uri)
        myCompilationUnits.remove(uri)

    private def topLevelTrees(topTree: Tree, source: SourceFile): List[SourceTree] =
        trees = new mutable.ListBuffer[SourceTree]

        def addTrees(tree: Tree): Unit =
            match tree:
            case PackageDef(_, stats): stats.foreach(addTrees)
            case (imp: Import): trees += SourceTree(imp, source)
            case (tree: TypeDef): trees += SourceTree(tree, source)
            case _: ()

        addTrees(topTree)
        trees.toList

    private def cleanup(tree: tpd.Tree)(using Context): Unit =
        """ Remove attachments and error out completers. The goal is to avoid
            having a completer hanging in a typed tree which can capture the context
            of a previous run. Note that typed trees can have untyped or partially
            typed children if the source contains errors.
        """
        seen = mutable.Set.empty[tpd.Tree]

        def cleanupTree(tree: tpd.Tree): Unit =
            seen += tree
            tree.foreachSubTree: t =>
                if (t.symbol.exists and t.hasType):
                    if (not t.symbol.isCompleted): t.symbol.info := UnspecifiedErrorType
                    #[ In some cases annotations are used on themself (possibly larger cycles).
                    *  This is the case with the java.lang.annotation.Target annotation, would end
                    *  in an infinite loop while cleaning. The `seen` is added to ensure that those
                    *  trees are not cleand twice.
                    *  TODO: Find a less expensive way to check for those cycles.
                    ]#
                    t.symbol.annotations.foreach: annot =>
                        if (annot.isEvaluated and not seen(annot.tree)): cleanupTree(annot.tree)
                t.removeAllAttachments()

        cleanupTree(tree)

    private def initialize(): Unit =
        """Initialize this driver and compiler.

           This is necessary because an `InteractiveDriver` can be put to work without having
           compiled anything (for instance, resolving a symbol coming from a different compiler in
           this compiler). In those cases, an un-initialized compiler may crash (for instance if
           late-compilation is needed).
        """
        run = compiler.newRun(using myInitCtx.fresh)
        myCtx := run.runContext
        run.compileUnits(Nil, myCtx)
