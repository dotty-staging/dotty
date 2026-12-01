# package dotty.tools
# package dotc
from .core import *
from .Contexts import *
from .SymDenotations import ClassDenotation
from .Symbols import *
from .Comments import Comment
from .util import FreshNameCreator, SourceFile, NoSource
from .util.Spans import Span
from .ast import tpd, untpd
from .tpd import Tree, TreeTraverser
from .ast.Trees import Import, Ident
from .typer import Nullables
from .core.Decorators import *
from .config import SourceVersion, Feature
from scala.annotation.internal import sharable
from scala.util.control import NoStackTrace
from .transform.MacroAnnotations import isMacroAnnotation
from scala.io import Codec

open class CompilationUnit #[protected]# (open val source: SourceFile, open val info: CompilationUnitInfo | Null):
    override open def toString: String = source.toString
    var untpdTree: untpd.Tree := untpd.EmptyTree
    var tpdTree: tpd.Tree := tpd.EmptyTree
    private val myIsJava: Boolean = source.ext.isJava  # `source` and `ext` are immutable, so cache the answer
    private val myIsMagic: Boolean = source.ext.isMagic

    open def isJava: Boolean = myIsJava
    """ Is this the compilation unit of a Java file"""

    open def isMagic: Boolean = myIsMagic
    """ Is this the compilation unit of a Java file"""

    open def typedAsJava: Boolean =
        """ Is this the compilation unit of a Java file, or TASTy derived from a Java file"""
        ext = source.ext
        ext.isJava or ext.isTasty and tastyInfo.exists(_.attributes.isJava)

    open def tastyInfo: Option[TastyInfo] =
        local = info
        if local == None: `None` else: local.tastyInfo

    var sourceVersion: Option[SourceVersion] := `None`
    """ The source version for this unit, as determined by a language import"""

    var pickled: Map[ClassSymbol, () => Array[Byte]] := Map.empty
    """ Pickled TASTY binaries, indexed by class."""

    open val freshNames: FreshNameCreator = new FreshNameCreator.Default
    """ The fresh name creator for the current unit.
        FIXME(#7661): This is not fine-grained enough to enable reproducible builds,
        see https://github.com/scala/scala/commit/f50ec3c866263448d803139e119b33afb04ec2bc
    """

    var needsInlining: Boolean := False
    """ Will be set to `true` if there are inline call that must be inlined after typer.
        The information is used in phase `Inlining` in order to avoid traversing trees that need no transformations.
    """

    var hasSpecializations: Boolean := False
    """ Set to `true` if there are inline traits (with or without Specialized context bounds)
        This is used by:
        DesugarSpecializedTraits, SpecializeInlineTraits, PruneInlineTraits
    """

    var hasMacroAnnotations: Boolean := False
    open def hasUnrollDefs: Boolean = unrolledClasses.nonEmpty
    var unrolledClasses: Set[Symbol] := Set.empty

    var needsMirrorSupport: Boolean := False
    """ Set to `true` if inliner added anonymous mirrors that need to be completed"""

    var needsStaging: Boolean := False
    """ Will be set to `true` if contains `Quote`.
        The information is used in phase `Staging`/`Splicing`/`PickleQuotes` in order to avoid traversing trees that need no transformations.
    """

    var needsCaptureChecking: Boolean := isMagic
    """ Will be set to true if the unit contains a captureChecking language import"""

    var needsSeparationChecking: Boolean := isMagic
    """ Will be set to true if the unit contains a captureChecking language import"""

    var safeMode: Boolean := False
    """ Will be set to true if unit was compiled with `safe` language import."""

    var magic: Boolean := isMagic
    """ Is set to true if extension is .mc or if unit was compiled with
        `magic` language import.
    """

    var knowsPureFuns: Boolean := isMagic
    """ Will be set to true if the unit contains a pureFunctions language import"""

    var adhocExtensions: Boolean := False
    """ Will be set to true if the unit contains an adhocExtensions language import.
        Its classes may then override non-open members of Magic classes in other source files.
    """

    var knowsInlineTraits: Boolean := False
    """ Will be set to true if the unit contains an inlineTrait language import"""

    var suspended: Boolean := False
    var suspendedAtInliningPhase: Boolean := False

    open def isSuspendable: Boolean = True
    """ Can this compilation unit be suspended"""

    var comments: List[Comment] := Nil
    """ List of all comments present in this compilation unit"""

    open val depRecorder: sbt.DependencyRecorder = sbt.DependencyRecorder()
    """ This is used to record dependencies to invalidate during incremental
        compilation, but only if `ctx.runZincPhases` is true.
    """

    open def suspend(hint: => String)(using Context): Nothing =
        """ Suspends the compilation unit by throwing a SuspendException
            and recording the suspended compilation unit
        """
        assert(isSuspendable)
        # Clear references to symbols that may become stale. No need to call
        # `depRecorder.sendToZinc()` since all compilation phases will be rerun
        # when this unit is unsuspended.
        depRecorder.clear()
        if not suspended:
            suspended := True
            currRun = ctx.run.nn
            currRun.suspendedUnits += self
            isInliningPhase = ctx.phase == Phases.inliningPhase
            if ctx.settings.XprintSuspension.value: currRun.suspendedHints += (self, (hint, isInliningPhase))
            if isInliningPhase: suspendedAtInliningPhase := True else: currRun.suspendedAtTyperPhase := True
        raise CompilationUnit.SuspendException()

    private var myAssignmentSpans: Map[Int, List[Span]] | Null := None

    open def assignmentSpans(using Context): Map[Int, List[Span]] =
        """ A map from (name-) offsets of all local variables in this compilation unit
            that can be tracked for being not null to the list of spans of assignments
            to these variables.
        """
        if myAssignmentSpans == None: myAssignmentSpans := Nullables.assignmentSpans
        myAssignmentSpans.nn

@sharable object NoCompilationUnit extends CompilationUnit(NoSource, info = None):
    override def isJava: Boolean = False
    override def isMagic: Boolean = False

    override def suspend(hint: => String)(using Context): Nothing =
        raise CompilationUnit.SuspendException()

    override def assignmentSpans(using Context): Map[Int, List[Span]] = Map.empty

object CompilationUnit:
    open class SuspendException extends Exception, NoStackTrace

    def apply(clsd: ClassDenotation, unpickled: Tree, forceTrees: Boolean)(using Context): CompilationUnit =
        """ Make a compilation unit for top class `clsd` with the contents of the `unpickled` tree"""
        compilationUnitInfo = clsd.symbol.compilationUnitInfo.nn
        file = compilationUnitInfo.associatedFile
        apply(
            SourceFile(file, ctx.settings.sourceroot.value, Codec(ctx.settings.encoding.value)),
            unpickled,
            forceTrees,
            compilationUnitInfo
        )

    def apply(source: SourceFile, unpickled: Tree, forceTrees: Boolean, info: CompilationUnitInfo)(using Context): CompilationUnit =
        """ Make a compilation unit, given picked bytes and unpickled tree"""
        assert(not unpickled.isEmpty, unpickled)
        unit1 = new CompilationUnit(source, info)
        unit1.tpdTree := unpickled
        if (forceTrees):
            force = new Force
            force.traverse(unit1.tpdTree)
            unit1.needsStaging := force.containsQuote
            unit1.needsInlining := force.containsInline
            unit1.hasMacroAnnotations := force.containsMacroAnnotation
        unit1

    def apply(path: String, source: String): CompilationUnit =
        """ Create a compilation unit corresponding to an in-memory String.
            Used for `compiletime.testing.typeChecks`.
        """
        src = SourceFile.virtual(path, source)
        new CompilationUnit(src, None)

    def apply(source: SourceFile, mustExistIfNotNull: Boolean = True)(using Context): CompilationUnit =
        """ Create a compilation unit corresponding to `source`.
            If `mustExistIfNotNull` is true, this will fail if `source` is not null but does not exist.
        """
        file = source.file

        src =
            if (not mustExistIfNotNull): source
            else if (file == None): source
            else if (file.isDirectory):
                report.error(em"expected file, received directory '{source.path}'")
                NoSource
            else if (not file.exists):
                report.error(em"source file not found: {source.path}")
                NoSource
            else: source

        info = if src.exists: CompilationUnitInfo(src.file) else: None
        new CompilationUnit(src, info)

    private class Force extends TreeTraverser:
        """ Force the tree to be loaded"""
        var containsQuote := False
        var containsInline := False
        var containsCaptureChecking := False
        var containsMacroAnnotation := False

        def traverse(tree: Tree)(using Context): Unit =
            if tree.symbol.`is`(Flags.Inline): containsInline := True
            match tree:
            case (_: tpd.Quote) | (_: tpd.QuotePattern): containsQuote := True
            case (tree: tpd.Apply) if tree.symbol == defn.QuotedTypeModule_of: containsQuote := True
            case Import(qual, selectors):
                match tpd.languageImport(qual):
                case Some(prefix):
                    for case untpd.ImportSelector(untpd.Ident(imported), untpd.EmptyTree, _) in selectors:
                        Feature.handleGlobalLanguageImport(prefix, imported)
                case _: ()
            case _: ()
            for annot in tree.symbol.annotations:
                if annot.isMacroAnnotation: ctx.compilationUnit.hasMacroAnnotations := True
            traverseChildren(tree)
