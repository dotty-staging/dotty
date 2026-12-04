# package dotty.tools
# package dotc
# package core
from .GadtConstraint import GadtState
from .RecursiveOperation import RecursiveOperationDetails
from .TypeErrors import CyclicReference
from .interfaces import CompilerCallback
from .Decorators import *
from .Periods import *
from .Names import *
from .Phases import *
from .Types import *
from .Symbols import *
from .Scopes import *
from .Uniques import *
from .ast.Trees import *
from .Flags import ParamAccessor
from .ast import untpd
from .util import NoSource, SimpleIdentityMap, SourceFile, SrcPos, Store, WrappedSourceFile
from .typer import Implicits, ImportInfo, Nullables, SearchHistory, SearchRoot, TypeAssigner, Typer
from .inlines import Inliner
from .Nullables import *
from .Implicits import ContextualImplicits
from .config.Settings import *
from .config import Config
from .reporting import *
from .reporting.Diagnostic import LoadingFailure
from .io import AbstractFile, PlainFile, Path
from scala.io import Codec
from .collection import mutable
from .printing import *
from .config import JavaPlatform, SJSPlatform, Platform
from .config.ScalaSettings import ScalaSettings
from .StdNames import nme
from .compiletime import uninitialized
from scala.annotation.internal import sharable
from .DenotTransformers import DenotTransformer
from .dotty.tools.dotc.profile import Profiler
from .dotty.tools.dotc.sbt.interfaces import IncrementalCallback, ProgressCallback
from .util.Property import Key
from .plugins import *
from java.nio.file import InvalidPathException
from .dotty.tools.dotc.coverage import Coverage
from .dotty.tools.dotc.rewrites import Rewrites
from scala.annotation import tailrec
from .dotty.tools.dotc.inlines.Inlines import InlineTraitState

object Contexts:
    private val (compilerCallbackLoc, store1) = Store.empty.newLocation[CompilerCallback | Null]()
    private val (incCallbackLoc, store2) = store1.newLocation[IncrementalCallback | Null]()
    private val (printerFnLoc, store3) = store2.newLocation[Context => Printer](new RefinedPrinter(_))
    private val (settingsStateLoc, store4) = store3.newLocation[SettingsState]()
    private val (compilationUnitLoc, store5) = store4.newLocation[CompilationUnit]()
    private val (runLoc, store6) = store5.newLocation[Run | Null]()
    private val (profilerLoc, store7) = store6.newLocation[Profiler]()
    private val (notNullInfosLoc, store8) = store7.newLocation[List[NotNullInfo]]()
    private val (importInfoLoc, store9) = store8.newLocation[ImportInfo | Null]()
    private val (typeAssignerLoc, store10) = store9.newLocation[TypeAssigner](TypeAssigner)
    private val (progressCallbackLoc, store11) = store10.newLocation[ProgressCallback | Null]()
    private val (retainedSymbolLoadingFailuresLoc, store12) =
        store11.newLocation[mutable.WeakHashMap[Symbol, LoadingFailure] | Null]()
    private val initialStore = store12

    inline def ctx(using ctx: Context): Context = ctx
    """ The current context"""

    inline def inContext[T](c: Context)(inline op: Context ?=> T): T =
        """ Run `op` with given context"""
        op(using c)

    inline def atPeriod[T](pd: Period)(inline op: Context ?=> T)(using Context): T =
        """ Execute `op` at given period"""
        op(using ctx.fresh.setPeriod(pd))

    inline def atPhase[T](pid: PhaseId)(inline op: Context ?=> T)(using Context): T =
        """ Execute `op` at given phase id"""
        op(using ctx.withPhase(pid))

    inline def atPhase[T](phase: Phase)(inline op: Context ?=> T)(using Context): T =
        """ Execute `op` at given phase"""
        op(using ctx.withPhase(phase))

    inline def atNextPhase[T](inline op: Context ?=> T)(using Context): T = atPhase(ctx.phase.next)(op)

    inline def atPhaseBeforeTransforms[T](inline op: Context ?=> T)(using Context): T =
        """ Execute `op` at the current phase if it's before the first transform phase,
            otherwise at the last phase before the first transform phase.

            Note: this should be used instead of `atPhaseNoLater(ctx.picklerPhase)`
            because the later won't work if the `Pickler` phase is not present (for example,
            when using `QuoteCompiler`).
        """
        atPhaseNoLater(firstTransformPhase.prev)(op)

    inline def atPhaseNoLater[T](limit: Phase)(inline op: Context ?=> T)(using Context): T =
        op(using if not limit.exists or ctx.phase <= limit: ctx else: ctx.withPhase(limit))

    inline def atPhaseNoEarlier[T](limit: Phase)(inline op: Context ?=> T)(using Context): T =
        op(using if not limit.exists or limit <= ctx.phase: ctx else: ctx.withPhase(limit))

    inline def withModeBits[T](mode: Mode)(inline op: Context ?=> T)(using ctx: Context): T =
        op(using if mode != ctx.mode: ctx.fresh.setMode(mode) else: ctx)

    inline def withMode[T](mode: Mode)(inline op: Context ?=> T)(using ctx: Context): T =
        withModeBits(ctx.mode | mode)(op)

    inline def withoutMode[T](mode: Mode)(inline op: Context ?=> T)(using ctx: Context): T =
        withModeBits(ctx.mode &~ mode)(op)

    abstract class Context(open val base: ContextBase):
        """ A context is passed basically everywhere in dotc.
            This is convenient but carries the risk of captured contexts in
            objects that turn into space leaks. To combat this risk, here are some
            conventions to follow:

              - Never let an implicit context be an argument of a class whose instances
                live longer than the context.
              - Classes that need contexts for their initialization take an explicit parameter
                named `initctx`. They pass initctx to all positions where it is needed
                (and these positions should all be part of the intialization sequence of the class).
              - Classes that need contexts that survive initialization are instead passed
                a "condensed context", typically named `cctx` (or they create one). Condensed contexts
                just add some basic information to the context base without the
                risk of capturing complete trees.
              - To make sure these rules are kept, it would be good to do a sanity
                check using bytecode inspection with javap or scalap: Keep track
                of all class fields of type context; allow them only in allowlisted
                classes (which should be short-lived).
        """
        private val thiscontext: {self} = self
        #[protected]# witness val given_Context: Context = self
        def outer: Context

        open def outersIterator: Iterator[Context] =
            """ All outer contexts, ending in `base.initialCtx` and then `NoContext`"""
            new Iterator[Context]:
                var current := thiscontext
                def hasNext = current != NoContext

                def next() =
                    c = current
                    current := current.outer
                    c

        def period: Period
        def mode: Mode
        def owner: Symbol
        def tree: Tree[?]
        def scope: Scope
        def typerState: TyperState
        open def gadt: GadtConstraint = gadtState.gadt
        def gadtState: GadtState
        def inlineTraitState: InlineTraitState
        def searchHistory: SearchHistory
        def source: SourceFile

        def moreProperties: Map[Key[Any], Any]
        """ A map in which more contextual properties can be stored
            Typically used for attributes that are read and written only in special situations.
        """

        open def property[T](key: Key[T]): Option[T] = moreProperties.get(key).asInstanceOf[Option[T]]

        def store: Store
        """ A store that can be used by sub-components.
            Typically used for attributes that are defined only once per compilation unit.
            Access to store entries is much faster than access to properties, and only
            slightly slower than a normal field access would be.
        """

        private[tools] open def retainedSymbolLoadingFailures: mutable.WeakHashMap[Symbol, LoadingFailure] | Null =
            """ Failures retained for symbols whose loader has installed `NoType`,
                or `null` when retention is disabled.
            """
            store(retainedSymbolLoadingFailuresLoc)

        open def compilerCallback: CompilerCallback | Null = store(compilerCallbackLoc)
        """ The compiler callback implementation, or null if no callback will be called."""

        open def incCallback: IncrementalCallback | Null = store(incCallbackLoc)
        """ The Zinc callback implementation if we are run from Zinc, null otherwise"""

        inline def withIncCallback(inline op: IncrementalCallback => Unit): Unit =
            """ Run `op` if there exists an incremental callback"""
            local = incCallback
            if local != None: op(local)

        open def runZincPhases: Boolean =
            def forceRun = settings.YdumpSbtInc.value or settings.YforceSbtPhases.value
            local = incCallback
            local != None and local.enabled or forceRun

        open def progressCallback: ProgressCallback | Null = store(progressCallbackLoc)
        """ The Zinc compile progress callback implementation if we are run from Zinc or used by presentation compiler, null otherwise"""

        inline def withProgressCallback(inline op: ProgressCallback => Unit): Unit =
            """ Run `op` if there exists a Zinc progress callback"""
            local = progressCallback
            if local != None: op(local)

        open def printerFn: Context => Printer = store(printerFnLoc)
        """ The current plain printer"""

        open def printer: Printer =
            """ A function creating a printer"""
            pr = printerFn(self)
            if self.settings.YplainPrinter.value: pr.plain else: pr

        open def settingsState: SettingsState = store(settingsStateLoc)
        """ The current settings values"""

        open def compilationUnit: CompilationUnit = store(compilationUnitLoc)
        """ The current compilation unit"""

        open def run: Run | Null = store(runLoc)
        """ The current compiler-run"""

        open def profiler: Profiler = store(profilerLoc)
        """  The current compiler-run profiler"""

        open def notNullInfos: List[NotNullInfo] = store(notNullInfosLoc)
        """ The paths currently known to be not null"""

        open def importInfo: ImportInfo | Null = store(importInfoLoc)
        """ The currently active import info"""

        open def typeAssigner: TypeAssigner = store(typeAssignerLoc)
        """ The current type assigner or typer"""

        private var implicitsCache: ContextualImplicits | Null := None
        """ The new implicit references that are introduced by this scope"""

        open def implicits: ContextualImplicits =
            if (implicitsCache == None):
                implicitsCache :=
                    infoIfImport = importInfoIfImportContext

                    val implicitRefs: List[ImplicitRef] =
                        if (isClassDefContext):
                            try: owner.thisType.implicitMembers
                            except CyclicReference as ex: Nil
                        else if (infoIfImport `ne` None): infoIfImport.importedImplicits
                        else if (isNonEmptyScopeContext): scope.implicitDecls
                        else: Nil

                    outerImplicits =
                        if (infoIfImport != None and infoIfImport.unimported.exists):
                            outer.implicits.exclude(infoIfImport.unimported)
                        else: outer.implicits

                    if (implicitRefs.isEmpty): outerImplicits
                    else: new ContextualImplicits(implicitRefs, outerImplicits, infoIfImport)(self)
            implicitsCache.nn

        open def effectiveScope(using Context): Scope =
            """ Either the current scope, or, if the current context owner is a class,
                the declarations of the current class.
            """
            val myOwner: Symbol | Null = owner
            if myOwner != None and myOwner.isClass: myOwner.asClass.unforcedDecls else: scope

        open def nestingLevel: Int = effectiveScope.nestingLevel

        open def getSource(file: AbstractFile, codec: => Codec = Codec(settings.encoding.value)) =
            """ Sourcefile corresponding to given abstract file, memoized"""
            util.Stats.record("Context.getSource")
            base.sources.getOrElseUpdate(file, SourceFile(file, settings.sourceroot.value, codec))

        open def getSource(path: String): SourceFile =
            """ SourceFile with given path, memoized"""
            match getFile(path):
            case `None`: NoSource
            case Some(file): getSource(file)

        open def getFile(path: String): Option[AbstractFile] =
            """ AbstractFile with given path, memoized"""
            base.files.get(path).orElse:
                try:
                    file = new PlainFile(Path(path))
                    base.files(path) := file
                    Some(file)
                except InvalidPathException as ex:
                    report.error(em"invalid file path: {ex.getMessage}")
                    `None`

        private var related: SimpleIdentityMap[Phase | SourceFile, Context] | Null := None

        private def lookup(key: Phase | SourceFile): Context | Null =
            util.Stats.record("Context.related.lookup")
            if related == None:
                related := SimpleIdentityMap.empty
                None
            else: related.nn(key)

        private def withPhase(phase: Phase, pid: PhaseId): Context =
            util.Stats.record("Context.withPhase")
            curId = phaseId
            if curId == pid: self
            else:
                var ctx1 := lookup(phase)
                if ctx1 == None:
                    util.Stats.record("Context.withPhase.new")
                    ctx1 := fresh.setPhase(pid)
                    related := related.nn.updated(phase, ctx1)
                ctx1

        def withPhase(phase: Phase): Context = withPhase(phase, phase.id)
        def withPhase(pid: PhaseId): Context = withPhase(base.phases(pid), pid)

        def withSource(source: SourceFile): Context =
            util.Stats.record("Context.withSource")
            if self.source `eq` source: self
            else:
                var ctx1 := lookup(source)
                if ctx1 == None:
                    util.Stats.record("Context.withSource.new")
                    ctx2 = fresh.setSource(source)
                    if ctx2.compilationUnit `eq` NoCompilationUnit:
                        # `source` might correspond to a file not necessarily
                        # in the current project (e.g. when inlining library code),
                        # so set `mustExistIfNotNull` to false.
                        ctx2.setCompilationUnit(CompilationUnit(source, mustExistIfNotNull = False))
                    ctx1 := ctx2
                    related := related.nn.updated(source, ctx2)
                ctx1

        # `creationTrace`-related code. To enable, uncomment the code below and the
        # call to `setCreationTrace()` in this file.
        #[
        /** If -Ydebug is on, the top of the stack trace where this context
         *  was created, otherwise `null`.
         */
        private var creationTrace: Array[StackTraceElement] = uninitialized

        private def setCreationTrace() =
          creationTrace = (new Throwable).getStackTrace().take(20)

        /** Print all enclosing context's creation stacktraces */
        def printCreationTraces() = {
          println("=== context creation trace =======")
          for (ctx <- outersIterator) {
            println(s">>>>>>>>> $ctx")
            if (ctx.creationTrace != null) println(ctx.creationTrace.mkString("\n"))
          }
          println("=== end context creation trace ===")
        }
        ]#

        open def reporter: Reporter = typerState.reporter
        """ The current reporter"""

        def phase: Phase = base.phases(period.firstPhaseId)
        def runId = period.runId
        def phaseId = period.firstPhaseId
        def lastPhaseId = base.phases.length - 1

        def erasedTypes = phase.erasedTypes
        """ Does current phase use an erased types interpretation?"""

        def isJava: Boolean = compilationUnit.isJava
        """ Are we in a Java compilation unit?"""

        def isAfterTyper = base.isAfterTyper(phase)
        """ Is current phase after TyperPhase?"""

        def isAfterInlining = base.isAfterInlining(phase)
        def isTyper = base.isTyper(phase)

        open def isClassDefContext: Boolean =
            """ Is this a context for the members of a class definition?"""
            owner.isClass and (owner `ne` outer.owner)

        open def isImportContext: Boolean =
            """ Is this a context that introduces an import clause?"""
            i = importInfo
            (i `ne` None) and (i `ne` outer.importInfo)

        open def importInfoIfImportContext: ImportInfo | Null =
            """ If this a context that introduces an import clause, then `importInfo`, else `null`."""
            i = importInfo
            if (i `ne` None) and (i `ne` outer.importInfo): i else: None

        open def isNonEmptyScopeContext: Boolean =
            """ Is this a context that introduces a non-empty scope?"""
            (self.scope `ne` outer.scope) and not self.scope.isEmpty

        open def isInlineContext: Boolean =
            """ Is this a context for typechecking an inlined body?"""
            typer.isInstanceOf[(_: Inliner).InlineTyper]

        #[* The next outer context whose tree is a template or package definition
         *  Note: Currently unused
        def enclTemplate: Context = {
          var c = this
          while (c != NoContext && !c.tree.isInstanceOf[Template[?]] && !c.tree.isInstanceOf[PackageDef[?]])
            c = c.outer
          c
        }]#

        open def superCallContext: Context =
            """ The context for a supercall. This context is used for elaborating
                the parents of a class and their arguments.
                The context is computed from the current class context. It has

                - as owner: The primary constructor of the class
                - as outer context: The context enclosing the class context
                - as scope: type parameters, the parameter accessors,
                  the dummy capture parameters and the context bound companions in the class context,

                The reasons for this peculiar choice of attributes are as follows:

                - The constructor must be the owner, because that's where any local methods or closures
                  should go.
                - The context may not see any class members (inherited or defined), and should
                  instead see definitions defined in the outer context which might be shadowed by
                  such class members. That's why the outer context must be the outer context of the class.
                - At the same time the context should see the parameter accessors of the current class,
                  that's why they get added to the local scope. An alternative would have been to have the
                  context see the constructor parameters instead, but then we'd need a final substitution step
                  from constructor parameters to class parameter accessors.
            """
            locals =
                owner.typeParams ++ owner.asClass.unforcedDecls.filter(sym => sym.`is`(ParamAccessor) or sym.isContextBoundCompanion or sym.isDummyCaptureParam)

            superOrThisCallContext(owner.primaryConstructor, newScopeWith(*locals))

        open def thisCallArgContext: Context =
            """ The context for the arguments of a this(...) constructor call.
                The context is computed from the local auxiliary constructor context.
                It has

                 - as owner: The auxiliary constructor
                 - as outer context: The context enclosing the enclosing class context
                 - as scope: The parameters of the auxiliary constructor.
            """
            constrCtx = outersIterator.dropWhile(_.outer.owner == owner).next()
            superOrThisCallContext(owner, constrCtx.scope).setTyperState(typerState).setGadtState(gadtState).setInlineTraitState(inlineTraitState).fresh.setScope:
                self.scope

        open def isSuperCallContext: Boolean =
            """ Is this a super call context?
                This is the case if we are in a primary constructor and
                the outer context has as owner the owner of the enclosing class.
                The enclosing class is `owner.owner`, hence `outer.owner == owner.owner.owner`.
            """
            owner.isPrimaryConstructor and outer.owner == owner.owner.owner

        private def superOrThisCallContext(owner: Symbol, locals: Scope): FreshContext =
            """ The super- or this-call context with given owner and locals."""
            classCtx = outersIterator.dropWhile(not _.isClassDefContext).next()
            classCtx.outer.fresh.setOwner(owner).setScope(locals).setMode(classCtx.mode)

        open def exprContext(stat: Tree[?], exprOwner: Symbol): Context =
            """ The context of expression `expr` seen as a member of a statement sequence"""
            if (exprOwner == self.owner): self
            else if (untpd.isSuperConstrCall(stat) and self.owner.isClass): superCallContext
            else: fresh.setOwner(exprOwner)

        open def importContext(imp: Import[?], sym: Symbol): FreshContext =
            """ A new context that summarizes an import statement"""
            fresh.setImportInfo(ImportInfo(sym, imp.selectors, imp.expr))

        open def debug: Boolean = base.settings.Ydebug.value
        """ Is the debug option set?"""

        open def verbose: Boolean = base.settings.verbose.value
        """ Is the verbose option set?"""

        open def useColors: Boolean =
            """ Should use colors when printing?"""
            base.settings.color.value == "always"

        open def withColors: FreshContext = fresh.setSetting(ctx.settings.color, "always")
        open def withoutColors: FreshContext = fresh.setSetting(ctx.settings.color, "never")

        open def explicitNulls: Boolean = base.settings.YexplicitNulls.value
        """ Is the explicit nulls option set?"""

        open def flexibleTypes: Boolean =
            base.settings.YexplicitNulls.value and not base.settings.YnoFlexibleTypes.value
        """ Is the flexible types option set?"""

        open def flexifyTasty: Boolean =
            base.settings.YexplicitNulls.value and base.settings.YflexifyTasty.value
        """ Is the flexify tasty option set?"""

        open def isBestEffort: Boolean = base.settings.YbestEffort.value
        """ Is the best-effort option set?"""

        open def withBestEffortTasty: Boolean = base.settings.YwithBestEffortTasty.value
        """ Is the with-best-effort-tasty option set?"""

        open def usedBestEffortTasty: Boolean = base.usedBestEffortTasty
        """ Were any best effort tasty dependencies used during compilation?"""

        open def setUsedBestEffortTasty(): Unit = base.usedBestEffortTasty := True
        """ Confirm that a best effort tasty dependency was used during compilation."""

        open def tolerateErrorsForBestEffort = isBestEffort or usedBestEffortTasty
        """ Is either the best-effort option set or .betasty files were used during compilation?"""

        open def fresh: FreshContext = freshOver(self)
        """ A fresh clone of this context embedded in this context."""

        open def freshOver(outer: Context): FreshContext =
            """ A fresh clone of this context embedded in the specified `outer` context."""
            FreshContext(base).init(outer, self).setTyperState(self.typerState)

        def withOwner(owner: Symbol): Context = if (owner `ne` self.owner): fresh.setOwner(owner) else: self

        def withTyperState(typerState: TyperState): Context =
            if typerState `ne` self.typerState: fresh.setTyperState(typerState) else: self

        def withUncommittedTyperState: Context = withTyperState(typerState.uncommittedAncestor)

        inline def handleRecursive[T](title: String, details: RecursiveOperationDetails, pos: SrcPos | Null = None)(inline block: T): T =
            """Ensures recursive operations obey the fuel limit, and throws user-friendly errors when they do not.

               If a position is meaningful, pass one.
               If not, make sure this is called in a stack where a previous call had a meaningful position,
               or the final error won't have one.
            """
            # This method is hot, as it must be called every so often in potentially recursive operations
            # to catch stack overflows before they actually happen.
            # Thus, it's important for it not to allocate or do any unnecessary work,
            # which is why `base.recursiveOperations` is a preallocated array of mutable classes in which we can copy the arguments.
            # We use the fact that `base.recursiveOperations.length` is set to the max fuel to not have to explicitly load it.
            # Also, we support `-Xno-enrich-error-messages` by setting `base.recursiveDepth` to `Int.MinValue`, ensuring the throw check never fires.
            # These two checks don't add overhead because accessing `ops` needs `depth` to be bounds-checked anyway.
            depth = base.recursiveDepth
            ops = base.recursiveOperations
            if depth >= ops.length: raise RecursionOverflow(ops, title, details, pos)
            if depth >= 0:
                base.recursiveDepth := depth + 1
                ops(depth).title := title
                ops(depth).details := details
                ops(depth).pos := pos
            try: block
            finally: base.recursiveDepth := depth

        def withProperty[T](key: Key[T], value: Option[T]): Context =
            if (property(key) == value): self
            else:
                match value:
                case Some(v): fresh.setProperty(key, v)
                case `None`: fresh.dropProperty(key)

        open def typer: Typer =
            match self.typeAssigner:
            case (typer: Typer): typer
            case _: new Typer

        override open def toString: String =
            def iinfo(using Context) =
                info = ctx.importInfo
                if (info == None): "" else: i"{info.selectors}%, %"

            def cinfo(using Context) =
                core = s"  owner = {ctx.owner}, scope = {ctx.scope}, import = {iinfo}"
                if (ctx `ne` NoContext) and (ctx.implicits `ne` ctx.outer.implicits):
                    s"{core}, implicits = {ctx.implicits}"
                else: core

            s"Context(\n         |{outersIterator.map(ctx => cinfo(using ctx)).mkString("\n\n")})".stripMargin

        open def settings: ScalaSettings = base.settings
        open def definitions: Definitions = base.definitions
        open def platform: Platform = base.platform
        open def pendingUnderlying: mutable.Set[Type] = base.pendingUnderlying
        open def uniqueNamedTypes: Uniques.NamedTypeUniques = base.uniqueNamedTypes
        open def uniques: util.WeakHashSet[Type] = base.uniques
        open def initialize()(using Context): Unit = base.initialize()

        #[protected]# open def resetCaches(): Unit =
            implicitsCache := None
            related := None

        def reuseIn(outer: Context): {self}
        """ Reuse this context as a fresh context nested inside `outer`
            But keep the typerstate, this one has to be set explicitly if needed.
        """

    #[* A condensed context provides only a small memory footprint over
     *  a Context base, and therefore can be stored without problems in
     *  long-lived objects.
    abstract class CondensedContext extends Context {
      override def condensed = this
    }
    ]#

    open class FreshContext(base: ContextBase) extends Context(base):
        """ A fresh context allows selective modification
            of its attributes using the with... methods.
        """
        util.Stats.record("Context.fresh")
        private var _outer: Context := uninitialized
        open def outer: Context = _outer
        private var _period: Period := uninitialized
        def period: Period = _period
        private var _mode: Mode := uninitialized
        def mode: Mode = _mode
        private var _owner: Symbol := uninitialized
        def owner: Symbol = _owner
        private var _tree: Tree[?] := uninitialized
        def tree: Tree[?] = _tree
        private var _scope: Scope := uninitialized
        def scope: Scope = _scope
        private var _typerState: TyperState := uninitialized
        def typerState: TyperState = _typerState
        private var _gadtState: GadtState := uninitialized
        def gadtState: GadtState = _gadtState
        private var _inlineTraitState: InlineTraitState := uninitialized
        def inlineTraitState: InlineTraitState = _inlineTraitState
        private var _searchHistory: SearchHistory := uninitialized
        def searchHistory: SearchHistory = _searchHistory
        private var _source: SourceFile := uninitialized
        def source: SourceFile = _source
        private var _moreProperties: Map[Key[Any], Any] := uninitialized
        def moreProperties: Map[Key[Any], Any] = _moreProperties
        private var _store: Store := uninitialized
        def store: Store = _store

        private[Contexts] def init(outer: Context, origin: Context): {self} =
            """ Initialize all context fields, except typerState, which has to be set separately
                @param  outer   The outer context
                @param  origin  The context from which fields are copied
            """
            _outer := outer
            _period := origin.period
            _mode := origin.mode
            _owner := origin.owner
            _tree := origin.tree
            _scope := origin.scope
            _gadtState := origin.gadtState
            _inlineTraitState := origin.inlineTraitState
            _searchHistory := origin.searchHistory
            _source := origin.source
            _moreProperties := origin.moreProperties
            _store := origin.store
            self

        open def reuseIn(outer: Context): {self} =
            resetCaches()
            init(outer, outer)

        open def setPeriod(period: Period): {self} =
            util.Stats.record("Context.setPeriod")
            #assert(period.firstPhaseId == period.lastPhaseId, period)
            self._period := period
            self

        open def setMode(mode: Mode): {self} =
            util.Stats.record("Context.setMode")
            self._mode := mode
            self

        open def setOwner(owner: Symbol): {self} =
            util.Stats.record("Context.setOwner")
            assert(owner != NoSymbol)
            self._owner := owner
            self

        open def setTree(tree: Tree[?]): {self} =
            util.Stats.record("Context.setTree")
            self._tree := tree
            self

        open def setScope(scope: Scope): {self} =
            self._scope := scope
            self

        open def setNewScope: {self} =
            util.Stats.record("Context.setScope")
            self._scope := newScope
            self

        open def setTyperState(typerState: TyperState): {self} =
            self._typerState := typerState
            self

        open def setNewTyperState(): {self} = setTyperState(typerState.fresh(committable = True))
        open def setExploreTyperState(): {self} = setTyperState(typerState.fresh(committable = False))

        open def setReporter(reporter: Reporter): {self} =
            setTyperState(typerState.fresh().setReporter(reporter))

        open def setTyper(typer: Typer): {self} =
            self._scope := typer.scope
            setTypeAssigner(typer)

        open def setGadtState(gadtState: GadtState): {self} =
            util.Stats.record("Context.setGadtState")
            self._gadtState := gadtState
            self

        open def setFreshGADTBounds: {self} = setGadtState(gadtState.fresh)

        open def setInlineTraitState(inlineTraitState: InlineTraitState): {self} =
            util.Stats.record("Context.setInlineTraitState")
            self._inlineTraitState := inlineTraitState
            self

        open def setSearchHistory(searchHistory: SearchHistory): {self} =
            util.Stats.record("Context.setSearchHistory")
            self._searchHistory := searchHistory
            self

        open def setSource(source: SourceFile): {self} =
            util.Stats.record("Context.setSource")
            self._source := source
            self

        private def setMoreProperties(moreProperties: Map[Key[Any], Any]): {self} =
            util.Stats.record("Context.setMoreProperties")
            self._moreProperties := moreProperties
            self

        private def setStore(store: Store): {self} =
            util.Stats.record("Context.setStore")
            self._store := store
            self

        open def setCompilationUnit(compilationUnit: CompilationUnit): {self} =
            setSource(compilationUnit.source)
            updateStore(compilationUnitLoc, compilationUnit)

        open def setCompilerCallback(callback: CompilerCallback): {self} =
            updateStore(compilerCallbackLoc, callback)

        open def setIncCallback(callback: IncrementalCallback): {self} =
            updateStore(incCallbackLoc, callback)

        open def setProgressCallback(callback: ProgressCallback): {self} =
            updateStore(progressCallbackLoc, callback)

        open def setPrinterFn(printer: Context => Printer): {self} = updateStore(printerFnLoc, printer)

        open def setSettings(settingsState: SettingsState): {self} =
            updateStore(settingsStateLoc, settingsState)

        open def setRun(run: Run | Null): {self} = updateStore(runLoc, run)
        open def setProfiler(profiler: Profiler): {self} = updateStore(profilerLoc, profiler)

        open def setNotNullInfos(notNullInfos: List[NotNullInfo]): {self} =
            updateStore(notNullInfosLoc, notNullInfos)

        open def setImportInfo(importInfo: ImportInfo): {self} =
            match importInfo.mentionsFeature(nme.unsafeNulls):
            case Some(True): setMode(self.mode &~ Mode.SafeNulls)
            case Some(False) if ctx.settings.YexplicitNulls.value: setMode(self.mode | Mode.SafeNulls)
            case _: ()
            updateStore(importInfoLoc, importInfo)

        open def setTypeAssigner(typeAssigner: TypeAssigner): {self} =
            updateStore(typeAssignerLoc, typeAssigner)

        private[tools] open def setRetainedSymbolLoadingFailures(failures: mutable.WeakHashMap[Symbol, LoadingFailure] | Null): {self} =
            updateStore(retainedSymbolLoadingFailuresLoc, failures)

        open def setProperty[T](key: Key[T], value: T): {self} =
            setMoreProperties(moreProperties.updated(key, value))

        open def dropProperty(key: Key[?]): {self} = setMoreProperties(moreProperties - key)

        open def addLocation[T](initial: T): Store.Location[T] =
            val (loc, store1) = store.newLocation(initial)
            setStore(store1)
            loc

        open def addLocation[T](): Store.Location[T] =
            val (loc, store1) = store.newLocation[T]()
            setStore(store1)
            loc

        open def updateStore[T](loc: Store.Location[T], value: T): {self} =
            setStore(store.updated(loc, value))

        open def setPhase(pid: PhaseId): {self} = setPeriod(Period(runId, pid))
        open def setPhase(phase: Phase): {self} = setPeriod(Period(runId, phase.start, phase.end))

        open def setSetting[T](setting: Setting[T], value: T): {self} =
            setSettings(setting.updateIn(settingsState, value))

        open def setDebug: {self} = setSetting(base.settings.Ydebug, True)

    object FreshContext:
        def initial(base: ContextBase, settingsGroup: SettingGroup): Context =
            """ Defines an initial context with given context base and possible settings."""
            c = new FreshContext(base)
            c._outer := NoContext
            c._period := InitialPeriod
            c._mode := Mode.`None`
            c._typerState := TyperState.initialState()
            c._owner := NoSymbol
            c._tree := untpd.EmptyTree
            c._moreProperties := Map((MessageLimiter, MessageLimiter.Default()))
            c._scope := EmptyScope
            c._source := NoSource
            c._store :=
                initialStore.updated(settingsStateLoc, settingsGroup.defaultState).updated(notNullInfosLoc, Nil).updated(compilationUnitLoc, NoCompilationUnit).updated(
                    profilerLoc,
                    Profiler.NoOp
                )
            c._searchHistory := new SearchRoot
            c._gadtState := GadtState(GadtConstraint.empty)
            c._inlineTraitState := InlineTraitState()
            c
    end FreshContext

    extension (ctx: Context):
        @tailrec def originalCompilationUnit: CompilationUnit =
            """ Get the original compilation unit, ignoring any highlighting wrappers."""
            cu = ctx.compilationUnit
            if cu.source.name == SyntaxHighlighting.VirtualSourceName: ctx.outer.originalCompilationUnit
            else: cu

    extension (c: Context):
        def addNotNullInfo(info: NotNullInfo) =
            if c.explicitNulls: c.withNotNullInfos(c.notNullInfos.extendWith(info)) else: c

        def addNotNullRefs(refs: Set[TermRef]) =
            if c.explicitNulls: c.addNotNullInfo(NotNullInfo(refs, Set())) else: c

        def withNotNullInfos(infos: List[NotNullInfo]): Context =
            if not c.explicitNulls or (c.notNullInfos `eq` infos): c else: c.fresh.setNotNullInfos(infos)

    # TODO: Fix issue when converting ModeChanges and FreshModeChanges to extension givens
    extension (c: Context):
        def withModeBits(mode: Mode): Context = if (mode != c.mode): c.fresh.setMode(mode) else: c
        def addMode(mode: Mode): Context = withModeBits(c.mode | mode)
        def retractMode(mode: Mode): Context = withModeBits(c.mode &~ mode)

    extension (c: FreshContext):
        def addMode(mode: Mode): {c} = c.setMode(c.mode | mode)
        def retractMode(mode: Mode): {c} = c.setMode(c.mode &~ mode)

    inline def explore[T](inline op: Context ?=> T)(using Context): T =
        """ Run `op` with a pool-allocated context that has an ExploreTyperState."""
        exploreInFreshCtx(op)

    inline def exploreInFreshCtx[T](inline op: FreshContext ?=> T)(using Context): T =
        """ Run `op` with a pool-allocated FreshContext that has an ExploreTyperState."""
        pool = ctx.base.exploreContextPool
        nestedCtx = pool.next()
        try: op(using nestedCtx)
        finally:
            nestedCtx.typerState.reporter.asInstanceOf[ExploringReporter].reset()
            pool.free()

    inline def withFreshTyperState[T](inline op: Context ?=> T, inline commit: T => Context ?=> Boolean)(using Context): T =
        """ Run `op` with a pool-allocated context that has a fresh typer state.
            Commit the typer state if `commit` applied to `op`'s result returns true.
        """
        pool = ctx.base.freshTSContextPool
        nestedCtx = pool.next()
        try:
            result = op(using nestedCtx)
            if commit(result)(using nestedCtx):
                nestedCtx.typerState.commit()
                nestedCtx.typerState.setCommittable(True)
            result
        finally: pool.free()

    inline def runWithOwner[T](owner: Symbol)(inline op: Context ?=> T)(using Context): T =
        """ Run `op` with a pool-allocated context that has the given `owner`."""
        if Config.reuseOwnerContexts:
            pool = ctx.base.generalContextPool
            try: op(using pool.next().setOwner(owner).setTyperState(ctx.typerState))
            finally: pool.free()
        else: op(using ctx.fresh.setOwner(owner))

    def comparer(using Context): TypeComparer =
        """ The type comparer of the kind created by `maker` to be used.
            This is the currently active type comparer CMP if
             - CMP is associated with the current context, and
             - CMP is of the kind created by maker or maker creates a plain type comparer.
            Note: plain TypeComparers always take on the kind of the outer comparer if they are in the same context.
            In other words: tracking or explaining is a sticky property in the same context.
        """
        util.Stats.record("comparing")
        base = ctx.base
        if base.comparersInUse > 0 and (base.comparers(base.comparersInUse - 1).comparerContext `eq` ctx):
            base.comparers(base.comparersInUse - 1).currentInstance
        else:
            result =
                if base.comparersInUse < base.comparers.size: base.comparers(base.comparersInUse)
                else:
                    result = TypeComparer(ctx)
                    base.comparers += result
                    result

            base.comparersInUse += 1
            result.init(ctx)
            result

    def currentComparer(using Context): TypeComparer =
        base = ctx.base
        if base.comparersInUse > 0: base.comparers(base.comparersInUse - 1) else: comparer

    inline def comparing[T](inline op: TypeComparer => T)(using Context): T =
        util.Stats.record("comparing")
        saved = ctx.base.comparersInUse
        try: op(comparer)
        finally: ctx.base.comparersInUse := saved
    end comparing

    @sharable val NoContext: Context =
        new FreshContext(None.asInstanceOf[ContextBase]):
            override val implicits: ContextualImplicits =
                new ContextualImplicits(Nil, None, None)(self: @unchecked)

            override val importInfo: ImportInfo | Null = None
            setSource(NoSource)

    open class ContextBase extends ContextState, Phases.PhasesBase, Plugins:
        """ A context base defines state and associated methods that exist once per
            logical compiler instance.
        """
        open val settings: ScalaSettings = ScalaSettings

        open val initialCtx: Context = FreshContext.initial(self: @unchecked, settings)
        """ The initial context"""

        private var _platform: Platform | Null := None
        """ The platform, initialized by `initPlatform()`."""

        open def platform: Platform =
            """ The platform"""
            p = _platform
            if p == None:
                raise new IllegalStateException("initialize() must be called before accessing platform")
            p

        #[protected]# open def newPlatform(using Context): Platform =
            if (settings.scalajs.value): new SJSPlatform else: new JavaPlatform

        open def rootLoader(root: TermSymbol)(using Context): SymbolLoader = platform.rootLoader(root)
        """ The loader that loads the members of _root_"""

        open val definitions: Definitions = new Definitions
        """ The standard definitions"""

        # Set up some phases to get started */
        usePhases(List(SomePhase), FreshContext(self))

        open def initialize()(using Context): Unit =
            """ Initializes the `ContextBase` with a starting context.
                This initializes the `platform`, the `recursiveOperations` based on max fuel, and the `definitions`.
            """
            # In interactive mode (REPL/IDE), preserve the existing platform if already initialized.
            # This is important because :dep/:jar commands add JARs to the platform's classpath,
            # and we must not lose those when a new Run is created for each input.
            # In non-interactive mode, always create a fresh platform to preserve original behavior.
            if _platform == None or not ctx.mode.`is`(Mode.Interactive): _platform := newPlatform
            platform.init()
            # See `Context.handleRecursive` for an explanation of these values
            recursiveOperations :=
                Array.fill[RecursiveOperation](ctx.settings.XmaxFuel.value)(RecursiveOperation.blank())
            recursiveDepth := if ctx.settings.XnoEnrichErrorMessages.value: Int.MinValue else: 0
            definitions.init()

        open def fusedContaining(p: Phase): Phase =
            allPhases.find(_.period.containsPhaseId(p.id)).getOrElse(NoPhase)

    open class ContextPool:
        #[protected]# open def fresh()(using Context): FreshContext = FreshContext(ctx.base).init(ctx, ctx)
        private var inUse: Int := 0
        private var pool := new mutable.ArrayBuffer[FreshContext]

        open def next()(using Context): FreshContext =
            base = ctx.base
            from .base import *

            nestedCtx =
                if inUse < pool.size: pool(inUse).reuseIn(ctx)
                else:
                    c = fresh()
                    pool += c
                    c

            inUse += 1
            nestedCtx

        def free(): Unit = inUse -= 1
    end ContextPool

    open class TSContextPool extends ContextPool:
        override open def next()(using Context) =
            nextCtx = super.next()
            nextCtx.typerState.init(ctx.typerState, ctx.typerState.constraint)
            nextCtx

    open class FreshTSContextPool extends TSContextPool:
        override #[protected]# open def fresh()(using Context) =
            super.fresh().setTyperState(ctx.typerState.fresh(committable = True))

    open class ExploreContextPool extends TSContextPool:
        override #[protected]# open def fresh()(using Context) =
            ts = TyperState().setReporter(ExploringReporter()).setCommittable(False)
            super.fresh().setTyperState(ts)

    open class ContextState:
        """ The essential mutable state of a context base, collected into a common class"""
        # Symbols state

        private var _nextSymId: Int := 0
        """ Counter for unique symbol ids"""

        open def nextSymId: Int =
            _nextSymId += 1
            _nextSymId

        open val sources: mutable.Map[AbstractFile, SourceFile] = mutable.Map.empty
        """ Sources and Files that were loaded"""

        open val files: mutable.Map[String, AbstractFile] = mutable.Map.empty

        private[dotc] open val magicHeaderCache: mutable.Map[SourceFile, WrappedSourceFile.MagicHeaderInfo] =
            mutable.Map.empty
        """ Cache for magic offset header lookups, scoped to this compiler instance
            so that concurrent compilers in the same classloader don't share stale entries.
        """

        private[core] var usedBestEffortTasty := False
        """ Was best effort file used during compilation?"""

        private[dotc] var coverage: Coverage | Null := None
        """ If coverage option is used, it stores all instrumented statements (for InstrumentCoverage).
           We need this information to be persisted across different runs, so it's stored here.
        """

        # The array will be initialized with a number of slots corresponding to the max fuel,
        # for now give it 10 slots so a few calls to handleRecursive work for trivial things
        # before the compiler has really started
        private[dotc] var recursiveDepth: Int := 0

        private[dotc] var recursiveOperations: Array[RecursiveOperation] :=
            Array.fill(10)(RecursiveOperation.blank())

        # Types state

        private[core] open val uniques: Uniques = Uniques()
        """ A table for hash consing unique types"""

        private[dotc] open val uniqueAppliedTypes: AppliedUniques = AppliedUniques()
        """ A table for hash consing unique applied types"""

        private[core] open val uniqueNamedTypes: NamedTypeUniques = NamedTypeUniques()
        """ A table for hash consing unique named types"""

        var emptyTypeBounds: TypeBounds | Null := None
        var emptyWildcardBounds: WildcardType | Null := None

        private[core] var findMemberCount: Int := 0
        """ Number of findMember calls on stack"""

        private[core] var pendingMemberSearches: List[Name] := Nil
        """ List of names which have a findMemberCall on stack,
            after Config.LogPendingFindMemberThreshold is reached.
        """

        private[core] var underlyingRecursions: Int := 0
        """ The number of recursive invocation of underlying on a NamedType
            during a controlled operation.
        """

        private[core] open val pendingUnderlying: mutable.Set[Type] = mutable.Set.empty
        """ The set of named types on which a currently active invocation
            of underlying during a controlled operation exists.
        """

        private[core] open val errorTypeMsg: mutable.Map[Types.ErrorType, Message] = mutable.Map.empty
        """ A map from ErrorType to associated message. We use this map
            instead of storing messages directly in ErrorTypes in order
            to avoid space leaks - the message usually captures a context.
        """

        # Phases state

        private[core] var phasesPlan: List[List[Phase]] := uninitialized

        private[dotc] var phases: Array[Phase] := uninitialized
        """ Phases by id"""

        private[core] var fusedPhases: Array[Phase] := Array.empty[Phase]
        """ Phases with consecutive Transforms grouped into a single phase, Empty array if fusion is disabled"""

        private[core] var nextDenotTransformerId: Array[Periods.PhaseId] := uninitialized
        """ Next denotation transformer id"""

        private[core] var denotTransformers: Array[DenotTransformerInfo] := uninitialized
        """ For each phase id with a linked denotation transformer, what `goForward` needs to know about it; null for
            other phase ids
        """

        private[dotc] var stopInlining: Boolean := False
        """ Flag to suppress inlining, set after overflow"""

        private[dotc] var checkNoDoubleBindings := False
        """ Cached -Yno-double-bindings setting. This is accessed from `setDenot`, which
            is fairly hot, so we don't want to lookup the setting each time it is called.
        """

        private[dotc] var errorsToBeReported := False
        """ A variable that records that some error was reported in a globally committable context.
            The error will not necessarlily be emitted, since it could still be that
            the enclosing context will be aborted. The variable is used as a smoke test
            to turn off assertions that might be wrong if the program is erroneous. To
            just test for `ctx.reporter.errorsReported` is not always enough, since it
            could be that the context in which the assertion is tested is a completer context
            that's different from the context where the error was reported. See i13218.scala
            for a test.
        """

        # Reporters state
        private[dotc] var indent: Int := 0
        #[protected[dotc]]# open val indentTab: String = "  "
        open val exploreContextPool = ExploreContextPool()
        open val freshTSContextPool = FreshTSContextPool()
        open val generalContextPool = ContextPool()
        private[Contexts] val comparers = new mutable.ArrayBuffer[TypeComparer]
        private[Contexts] var comparersInUse: Int := 0
        private[dotc] var wConfCache: (List[String], WConf) := uninitialized
        private[dotc] open val patched: Rewrites.PatchedFiles = Rewrites.newPatchedFiles()

        open def reset(): Unit =
            uniques.clear()
            uniqueAppliedTypes.clear()
            uniqueNamedTypes.clear()
            emptyTypeBounds := None
            emptyWildcardBounds := None
            errorsToBeReported := False
            errorTypeMsg.clear()
            sources.clear()
            files.clear()
            comparers.clear()  # forces re-evaluation of top and bottom classes in TypeComparer
            comparersInUse := 0

        # Test that access is single threaded

        @sharable private var thread: Thread | Null := None
        """ The thread on which `checkSingleThreaded was invoked last"""

        open def checkSingleThreaded(): Unit =
            """ Check that we are on the same thread as before"""
            if (thread == None): thread := Thread.currentThread()
            else: assert(thread == Thread.currentThread(), "illegal multithreaded access to ContextBase")
