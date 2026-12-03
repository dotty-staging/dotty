# package dotty.tools
# package dotc
from .core import *
from .core.TypeErrors import CyclicReference
from .Contexts import *
from .Periods import *
from .Symbols import *
from .Scopes import *
from .Names import Name
from .Denotations import Denotation
from .typer import Typer
from .typer.ImportInfo import withRootImports
from .Decorators import *
from .io import AbstractFile
from .Phases import unfusedPhases, Phase
from .sbt.interfaces import ProgressCallback
from .util import *
from .reporting import WConf
from .WConf import Suppression, Action, MessageFilter
from .reporting import Diagnostic
from .Diagnostic import Warning
from .reporting import Profile
from .rewrites import Rewrites
from .profile import Profiler
from .quoted import QuotesCache
from .printing import XprintMode
from .typer import ImplicitRunInfo
from .config import Feature
from .StdNames import nme
from .Spans import Span
from java.io import BufferedWriter, OutputStreamWriter
from java.nio.charset import StandardCharsets
from scala.collection import mutable
from .mutable import ListBuffer
from scala.io import Codec
from .Run import Progress
from .Comments import docCtx
from .inlines.Inlines import InlineTraitState
from scala.compiletime import uninitialized
from .dotty.tools.dotc.transform import MegaPhase
from .dotty.tools.dotc.transform import Pickler
from .dotty.tools.dotc.transform.Pickler import AsyncTastyHolder
from .dotty.tools.dotc.util.chaining import *
from java.util import Timer, TimerTask

open class Run(comp: Compiler, ictx: Context) extends ImplicitRunInfo, ConstraintRunInfo, cc.CaptureRunInfo:
    """ A compiler run. Exports various methods to compile source files"""
    private var myImportSuggestionBudget: Int :=
        """ Default timeout to stop looking for further implicit suggestions, in ms.
            This is usually for the first import suggestion; subsequent suggestions
            may get smaller timeouts. @see ImportSuggestions.reduceTimeBudget
        """
        Int.MinValue
    # sentinel value; means whatever is set in command line option

    open def importSuggestionBudget =
        if myImportSuggestionBudget == Int.MinValue: ictx.settings.XimportSuggestionTimeout.value
        else: myImportSuggestionBudget

    open def importSuggestionBudget_=(x: Int) = myImportSuggestionBudget := x

    @volatile var isCancelled := False
    """ If this variable is set to `true`, some core typer operations will
        return immediately. Currently these early abort operations are
        `Typer.typed` and `Implicits.typedImplicit`.
    """

    private var compiling := False
    private var myUnits: List[CompilationUnit] := Nil
    private var myUnitsCached: List[CompilationUnit] := Nil
    private var myFiles: Set[AbstractFile] := Set.empty

    # `@nowarn` annotations by source file, populated during typer
    private val mySuppressions: mutable.LinkedHashMap[SourceFile, ListBuffer[Suppression]] =
        mutable.LinkedHashMap.empty

    # source files whose `@nowarn` annotations are processed
    private val mySuppressionsComplete: mutable.Set[SourceFile] = mutable.Set.empty

    # warnings issued before a source file's `@nowarn` annotations are processed, suspended so that `@nowarn` can filter them
    private val mySuspendedMessages: mutable.LinkedHashMap[SourceFile, mutable.LinkedHashSet[Warning]] =
        mutable.LinkedHashMap.empty

    object suppressions:
        # When the REPL creates a new run (ReplDriver.compile), parsing is already done in the old context, with the
        # previous Run. Parser warnings were suspended in the old run and need to be copied over so they are not lost.
        # Same as scala/scala/commit/79ca1408c7.
        def initSuspendedMessages(oldRun: Run | Null) =
            mySuspendedMessages.clear()
            if oldRun != None: mySuspendedMessages ++= oldRun.mySuspendedMessages

        def suppressionsComplete(source: SourceFile) = source == NoSource or mySuppressionsComplete(source)

        def addSuspendedMessage(warning: Warning) =
            mySuspendedMessages.getOrElseUpdate(warning.pos.source, mutable.LinkedHashSet.empty) += warning

        def nowarnAction(dia: Diagnostic): {Action.Warning} | {Action.Verbose} | {Action.Silent} =
            match mySuppressions.get(dia.pos.source):
            case Some(suppressions):
                matching = suppressions.iterator.filter(_.matches(dia))
                if matching.hasNext:
                    s = matching.next()
                    for other in matching: if not other.used: other.markSuperseded()  # superseded unless marked used later
                    s.markUsed()
                    if s.verbose: Action.Verbose else: Action.Silent
                else: Action.Warning
            case none: Action.Warning

        def registerNowarn(annotPos: SourcePosition, range: Span)(conf: String, pos: SrcPos)(using Context): Unit =
            var verbose := False

            filters =
                match conf:
                case "": List(MessageFilter.Any)
                case "none": List(MessageFilter.`None`)
                case "verbose" | "v":
                    verbose := True
                    List(MessageFilter.Any)
                case conf:
                    WConf.parseFilters(conf).left.map: parseErrors =>
                        report.warning(s"Invalid message filter\n{parseErrors.mkString("\n")}", pos)
                        List(MessageFilter.`None`)
                    .merge

            addSuppression(Suppression(annotPos, filters, range.start, range.end, verbose))

        def addSuppression(sup: Suppression): Unit =
            suppressions = mySuppressions.getOrElseUpdate(sup.annotPos.source, ListBuffer.empty)
            if sup.start != sup.end: suppressions += sup

        def reportSuspendedMessages(source: SourceFile)(using Context): Unit =
            # sort suppressions. they are not added in any particular order because of lazy type completion
            for sups in mySuppressions.get(source): mySuppressions(source) := sups.sortBy(sup => 0 - sup.start)
            mySuppressionsComplete += source
            mySuspendedMessages.remove(source).foreach(_.foreach(ctx.reporter.issueIfNotSuppressed))

        def runFinished()(using Context): Unit =
            hasErrors = ctx.reporter.hasErrors
            # report suspended messages (in case the run finished before typer)
            mySuspendedMessages.keysIterator.toList.foreach(reportSuspendedMessages)
            # report unused nowarns only if all all phases are done
            if not hasErrors and ctx.settings.WunusedHas.nowarn:
                for source in mySuppressions.keysIterator.toList:
                    for sups in mySuppressions.remove(source):
                        suppressions = sups.reverse.toList
                        for sup in suppressions:  # duplicate  # invalid suppression, don't report as unused
                            if not sup.used and not suppressions.exists(s => s.ne(sup) and s.used and s.annotPos == sup.annotPos) and sup.filters != List(MessageFilter.`None`):
                                more = if sup.superseded: " but matches a diagnostic" else: ""
                                report.warning("@nowarn annotation does not suppress any warnings" + more, sup.annotPos)
    end suppressions

    open def units: List[CompilationUnit] = myUnits
    """ The compilation units currently being compiled, this may return different
        results over time.
    """

    private def units_=(us: List[CompilationUnit]): Unit = myUnits := us
    var suspendedUnits: ListBuffer[CompilationUnit] := ListBuffer.empty
    var suspendedHints: mutable.Map[CompilationUnit, (String, Boolean)] := mutable.Map.empty

    var suspendedAtTyperPhase: Boolean := False
    """ Were any units suspended in the typer phase? if so then pipeline tasty can not complete."""

    open def checkSuspendedUnits(newUnits: List[CompilationUnit])(using Context): Unit =
        if newUnits.isEmpty and suspendedUnits.nonEmpty and not ctx.reporter.errorsReported:
            where =
                if suspendedUnits.size == 1: i"in {suspendedUnits.head}."
                else: i"among\n                |\n                |  {suspendedUnits.toList}%, %\n                |"

            enableXprintSuspensionHint =
                if ctx.settings.XprintSuspension.value: ""
                else: "\n\nCompile with -Xprint-suspension for information."

            report.error:
                em"Cyclic macro dependencies {where}\n                    |Compilation stopped since no further progress can be made.\n                    |\n                    |To fix this, place macros in one set of files and their callers in another.{enableXprintSuspensionHint}"

    open def files: Set[AbstractFile] =
        """ The files currently being compiled (active or suspended).
            This may return different results over time.
            These files do not have to be source files since it's possible to compile
            from TASTY.
        """
        if (myUnits `ne` myUnitsCached):
            myUnitsCached := myUnits
            myFiles :=
                (myUnits ++ suspendedUnits).map(_.source.file).collect:
                    case (f: AbstractFile): f
                .toSet
        myFiles

    private val lateFiles = mutable.Set.empty[AbstractFile]
    """ The source files of all late entered symbols, as a set"""

    open val staticRefs = util.EqHashMap[Name, Denotation](initialCapacity = 1024)
    """ A cache for static references to packages and classes"""

    private val finalizeActions = ListBuffer.empty[() => Unit]
    """ Actions that need to be performed at the end of the current compilation run"""

    private var _progress: Progress | Null := None  # Set if progress reporting is enabled

    private inline def trackProgress(using Context)(inline op: Context ?=> Progress => Unit): Unit =
        foldProgress(())(op)

    private inline def foldProgress[T](using Context)(inline default: T)(inline op: Context ?=> Progress => T): T =
        local = _progress
        if local != None: op(using ctx)(local) else: default

    open def didEnterUnit(unit: CompilationUnit)(using Context): Boolean =
        foldProgress(True #[ should progress by default ]#)(_.tryEnterUnit(unit))

    open def canProgress()(using Context): Boolean = foldProgress(True #[ not cancelled by default ]#)(p => not p.checkCancellation())

    open def doAdvanceUnit()(using Context): Unit =
        trackProgress: progress =>
            progress.currentUnitCount += 1  # trace that we completed a unit in the current (sub)phase
            progress.refreshProgress()

    open def doAdvanceLate()(using Context): Unit =
        trackProgress: progress =>
            progress.currentLateUnitCount += 1  # trace that we completed a late compilation
            progress.refreshProgress()

    private def doEnterPhase(currentPhase: Phase)(using Context): Unit =
        trackProgress(progress => progress.enterPhase(currentPhase))

    private def cancelInterrupted(): Unit =
        """ interrupt the thread and set cancellation state"""
        try: trackProgress(_.cancel())
        finally: Thread.currentThread().interrupt()

    private def doAdvancePhase(currentPhase: Phase, wasRan: Boolean)(using Context): Unit =
        trackProgress: progress =>
            progress.currentUnitCount := 0  # reset unit count in current (sub)phase
            progress.currentCompletedSubtraversalCount := 0  # reset subphase index to initial
            progress.seenPhaseCount += 1  # trace that we've seen a (sub)phase
            if wasRan:
                # add an extra traversal now that we completed a (sub)phase
                progress.completedTraversalCount += 1
            else:
                # no subphases were ran, remove traversals from expected total
                progress.totalTraversals -= currentPhase.traversals

    private def tryAdvanceSubPhase()(using Context): Unit =
        trackProgress: progress =>
            if progress.canAdvanceSubPhase:
                progress.currentUnitCount := 0  # reset unit count in current (sub)phase
                progress.seenPhaseCount += 1  # trace that we've seen a (sub)phase
                progress.completedTraversalCount += 1  # add an extra traversal now that we completed a (sub)phase
                progress.currentCompletedSubtraversalCount += 1  # record that we've seen a subphase
                if not progress.isCancelled(): progress.tickSubphase()

    private var myAsyncTastyWritten := False
    """ if true, then we are done writing pipelined TASTy files (i.e. finished in a previous run.)"""

    private var _asyncTasty: Option[AsyncTastyHolder] := `None`

    open def asyncTasty: Option[AsyncTastyHolder] = _asyncTasty
    """ populated when this run needs to write pipeline TASTy files."""

    private def initializeAsyncTasty()(using Context): () => Unit =
        # should we provide a custom ExecutionContext?
        # currently it is just used to call the `apiPhaseCompleted` and `dependencyPhaseCompleted` callbacks in Zinc
        from scala.concurrent.ExecutionContext.Implicits import global
        async = AsyncTastyHolder.init
        _asyncTasty := Some(async)
        () => async.cancel()

    private def syncAsyncTasty()(using Context): Unit =
        """ Wait for async TASTy operations (including Zinc callbacks like
            `apiPhaseCompleted`/`dependencyPhaseCompleted`) to complete and relay any
            buffered reports. This must happen before we return to Zinc, which calls
            `getCycleResultOnce` immediately after. See scala/scala3#25774.
        """
        for async in _asyncTasty:
            for bufferedReporter in async.sync():
                for report in bufferedReporter.resetReports():
                    from .reporting import Diagnostic
                    match report:
                    case Pickler.Report.Error(msg, pos): ctx.reporter.report(Diagnostic.Error(msg(ctx), pos))
                    case Pickler.Report.Warning(msg, pos): ctx.reporter.report(Diagnostic.Warning(msg(ctx), pos))
                    case Pickler.Report.Log(msg): ctx.reporter.report(Diagnostic.Info(msg, NoSourcePosition))

    var pureFunsImportEncountered := False
    """ Will be set to true if any of the compiled compilation units contains
        a pureFunctions language import.
    """

    var inlineTraitsImportEncountered := False
    """ Will be set to true if any of the compiled compilation units contains
        an inlineTraits language import.
    """

    var ccEnabledSomewhere := Feature.ccEnabledBySetting(using ictx)
    """ Will be set to true if experimental.captureChecking is enabled
        or any of the compiled compilation units contains a captureChecking language import.
    """

    var cyclicReferenceTrace: CyclicReference.Trace | Null := None
    """ If -explain-cycles is set, a trace of cyclic reference dependencies, otherwise null"""

    private var myEnrichedErrorMessage := False

    open def compile(files: List[AbstractFile]): Unit =
        try: compileSources(files.map(runContext.getSource(_)))
        except Throwable as _ex_ :
            match _ex_ :
            case (ex: Exception) if not self.enrichedErrorMessage:
                files1 = if units.isEmpty: files else: units.map(_.source)
                report.echo(self.enrichErrorMessage(s"exception occurred while compiling {files1.map(_.path)}"))
                raise ex
            case _: raise

    open def compileSources(sources: List[SourceFile]): Unit =
        """ TODO: There's a fundamental design problem here: We assemble phases using `fusePhases`
            when we first build the compiler. But we modify them with -Yskip, -Ystop
            on each run. That modification needs to either transform the tree structure,
            or we need to assemble phases on each run, and take -Yskip, -Ystop into
            account. I think the latter would be preferable.
        """
        if (sources `forall` (_.exists)):
            units := sources.map(CompilationUnit(_))
            compileUnits()

    open def compileUnits(us: List[CompilationUnit]): Unit =
        units := us
        compileUnits()

    open def compileUnits(us: List[CompilationUnit], ctx: Context): Unit =
        units := us
        compileUnits()(using ctx)

    var profile: Profile := Profile.`None`

    private def compileUnits()(using Context) =
        Stats.maybeMonitored:
            if (not ctx.mode.`is`(Mode.Interactive)): #[ IDEs might have multi-threaded access, accesses are synchronized ]# ctx.base.checkSingleThreaded()
            compiling := True
            Feature.checkDeprecatedSettingFeatures
            profile :=
                if ctx.settings.Vprofile.value or not ctx.settings.VprofileSortedBy.value.isEmpty or ctx.settings.VprofileDetails.value != 0:
                    Profile.Active(ctx.settings.VprofileDetails.value.max(0).min(1000))
                else: Profile.`None`

            # If testing pickler, make sure to stop after pickling phase:
            stopAfter =
                if (ctx.settings.YtestPickler.value): List("pickler") else: ctx.settings.YstopAfter.value

            runCtx = ctx.fresh
            runCtx.setProfiler(Profiler())
            pluginPlan = ctx.base.addPluginPhases(ctx.base.phasePlan)

            phases =
                ctx.base.fusePhases(
                    pluginPlan,
                    ctx.settings.Yskip.value,
                    ctx.settings.YstopBefore.value,
                    ctx.settings.Ycheck.value
                )

            ctx.base.usePhases(phases, runCtx)
            if ctx.settings.YnoDoubleBindings.value: ctx.base.checkNoDoubleBindings := True

            def runPhases(allPhases: Array[Phase])(using Context) =
                var lastPrintedTree: PrintedTree := NoPrintedTree
                profiler = ctx.profiler
                var phasesWereAdjusted := False

                var forceReachPhaseMaybe :=
                    if (ctx.isBestEffort and phases.exists(_.phaseName == "typer")): Some("typer") else: `None`

                def matchesStopAfter(p: Phase): Boolean =
                    match p:
                    case (mp: dotty.tools.dotc.transform.MegaPhase):
                        mp.miniPhases.exists(sub => stopAfter.contains(sub.phaseName))
                    case _: stopAfter.contains(p.phaseName)

                var stopped := False
                var i := 0
                while i < allPhases.length and not stopped:
                    phase = allPhases(i)
                    doEnterPhase(phase)
                    phaseWillRun = phase.isRunnable or forceReachPhaseMaybe.nonEmpty
                    if phaseWillRun:
                        Stats.trackTime(s"phase time ms/{phase}"):
                            start = System.currentTimeMillis
                            profiler.onPhase(phase):
                                try: units := phase.runOn(units)
                                except InterruptedException: cancelInterrupted()
                            if (ctx.settings.Vprint.value.containsPhase(phase)):
                                for unit in units:
                                    def printCtx(unit: CompilationUnit) =
                                        phase.printingContext(ctx.fresh.setPhase(phase.next).setCompilationUnit(unit))

                                    lastPrintedTree := printTree(lastPrintedTree)(using printCtx(unit))
                            if forceReachPhaseMaybe.contains(phase.phaseName): forceReachPhaseMaybe := `None`
                            report.informTime(s"{phase} ", start)
                            Stats.record(s"total trees at end of {phase}", ast.Trees.ntrees)
                            for unit in units: Stats.record(s"retained typed trees at end of {phase}", unit.tpdTree.treeSize)
                            ctx.typerState.gc()
                        if not phasesWereAdjusted:
                            phasesWereAdjusted := True
                            if not Feature.ccEnabledSomewhere:
                                ctx.base.unlinkPhaseAsDenotTransformer(Phases.checkCapturesPhase.prev)
                                ctx.base.unlinkPhaseAsDenotTransformer(Phases.checkCapturesPhase)
                    doAdvancePhase(phase, wasRan = phaseWillRun)
                    if matchesStopAfter(phase): stopped := True
                    i += 1
                profiler.finished()

            fusedPhases = runCtx.base.allPhases
            if ctx.settings.explainCyclic.value: cyclicReferenceTrace := new CyclicReference.Trace
            runCtx.withProgressCallback: cb =>
                _progress := Progress(cb, self, fusedPhases.map(_.traversals).sum)

            val cancelAsyncTasty: () => Unit =
                if not myAsyncTastyWritten and Phases.picklerPhase.exists and not ctx.settings.XearlyTastyOutput.isDefault:
                    initializeAsyncTasty()
                else: () => ()

            showProgress(runPhases(allPhases = fusedPhases)(using runCtx))
            cancelAsyncTasty()
            syncAsyncTasty()
            suppressions.runFinished()
            ctx.reporter.finalizeReporting()
            if (not ctx.reporter.hasErrors): Rewrites.writeBack()
            while (finalizeActions.nonEmpty and canProgress()):
                action = finalizeActions.remove(0)
                action()
            ctx.docCtx.foreach(_.removeStale())
            compiling := False

    private var myCompilingSuspended: Boolean := False

    open def isCompilingSuspended: Boolean = myCompilingSuspended
    """ Is this run started via a compilingSuspended?"""

    open def compileSuspendedUnits(us: List[CompilationUnit], asyncTastyWritten: Boolean): Unit =
        """ Compile units `us` which were suspended in a previous run,
            also signal if all necessary async tasty files were written in a previous run.
        """
        myCompilingSuspended := True
        myAsyncTastyWritten := asyncTastyWritten
        for unit in us: unit.suspended := False
        compileUnits(us)

    open def lateCompile(file: AbstractFile, typeCheck: Boolean)(using Context): Unit =
        """ Enter top-level definitions of classes and objects contained in source file `file`.
            The newly added symbols replace any previously entered symbols.
            If `typeCheck = true`, also run typer on the compilation unit, and set
            `rootTreeOrProvider`.
        """
        if (not files.contains(file) and not lateFiles.contains(file)):
            lateFiles += file
            unit = CompilationUnit(ctx.getSource(file))
            unitCtx = runContext.fresh.setCompilationUnit(unit).withRootImports

            def process()(using Context) =
                ctx.typer.lateEnterUnit(typeCheck): doTypeCheck =>
                    if compiling: finalizeActions += doTypeCheck else: doTypeCheck()

            process()(using unitCtx)

    private inline val debugPrintProgress = False
    """ If set to true, prints every 10 seconds the files currently being compiled.
        Turn this flag on if you want to find out which test among many takes more time
        to compile than the others or causes an infinite loop in the compiler.
    """

    private inline val printProgressPeriod = 10000
    """ Period between progress reports, in ms"""

    private def showProgress(proc: => Unit)(using Context): Unit =
        """ Shows progress if debugPrintProgress is true"""
        if not debugPrintProgress: proc
        else:
            watchdog =
                new TimerTask:
                    def run() = println(i"[compiling {units}]")

            try:
                (new Timer).schedule(watchdog, printProgressPeriod, printProgressPeriod)
                proc
            finally: watchdog.cancel()

    private sealed trait PrintedTree
    private case class SomePrintedTree(phase: String, tree: String) extends PrintedTree  #[final]#
    private object NoPrintedTree extends PrintedTree

    private def printTree(last: PrintedTree)(using Context): PrintedTree =
        unit = ctx.compilationUnit
        fusedPhase = ctx.phase.prev.megaPhase
        echoHeader = f"[[syntax trees at end of {fusedPhase}%25s]] // {unit.source}"
        tree = if ctx.isAfterTyper: unit.tpdTree else: unit.untpdTree
        treeString = fusedPhase.show(tree)
        match last:
        case SomePrintedTree(phase, lastTreeString) if lastTreeString == treeString:
            report.echo(s"{echoHeader}: unchanged since {phase}")
            last
        case SomePrintedTree(phase, lastTreeString) if ctx.settings.XprintDiff.value or ctx.settings.XprintDiffDel.value:
            diff = DiffUtil.mkColoredCodeDiff(treeString, lastTreeString, ctx.settings.XprintDiffDel.value)
            report.echo(s"{echoHeader}\n{diff}\n")
            SomePrintedTree(fusedPhase.phaseName, treeString)
        case _:
            report.echo(s"{echoHeader}\n{treeString}\n")
            SomePrintedTree(fusedPhase.phaseName, treeString)

    open def compileFromStrings(scalaSources: List[String], javaSources: List[String] = Nil): Unit =
        def sourceFile(source: String, isJava: Boolean): SourceFile =
            uuid = java.util.UUID.randomUUID().toString
            ext = if (isJava): "java" else: "scala"
            name = s"compileFromString-{uuid}.{ext}"
            SourceFile.virtual(name, source)

        sources =
            scalaSources.map(sourceFile(_, isJava = False)) ++ javaSources.map(sourceFile(_, isJava = True))

        compileSources(sources)

    open def printSummary(): Unit =
        """ Print summary of warnings and errors encountered"""
        printMaxConstraint()
        printMaxPath()
        r = runContext.reporter
        if not r.errorsReported: profile.printSummary()
        r.summarizeUnreportedWarnings()
        r.printSummary()

    override open def reset(): Unit =
        super[ImplicitRunInfo].reset()
        super[ConstraintRunInfo].reset()
        super[CaptureRunInfo].reset()
        # TODO: This makes `runContext` unusable after being reset.
        myCtx := None.asInstanceOf[Context]
        myUnits := Nil
        myUnitsCached := Nil

    #[protected]# open def rootContext(using Context): Context =
        """ Produces the following contexts, from outermost to innermost

              bootStrap:   A context with next available runId and a scope consisting of
                           the RootPackage _root_
              start        A context with RootClass as owner and the necessary initializations
                           for type checking.
              imports      For each element of RootImports, an import context
        """
        ctx.initialize()
        ctx.base.setPhasePlan(comp.phases)
        rootScope = newScope(0)
        bootstrap = ctx.fresh.setPeriod(Period(comp.nextRunId, FirstPhaseId)).setScope(rootScope)
        rootScope.enter(ctx.definitions.RootPackage)(using bootstrap)

        # GADT constraints and inline trait origins recorded while compiling must not
        # end up in the root context, which may be shared with later runs.
        var start :=
            bootstrap.fresh.setOwner(defn.RootClass).setTyper(new Typer).addMode(Mode.ImplicitsEnabled).setTyperState(ctx.typerState.fresh(ctx.reporter)).setFreshGADTBounds.setInlineTraitState:
                InlineTraitState()

        if ctx.settings.YexplicitNulls.value and not Feature.enabledBySetting(nme.unsafeNulls):
            start := start.addMode(Mode.SafeNulls)
        ctx.initialize()(using start)  # re-initialize the base context with start
        # Cache unpickled quote templates for the whole run (keyed by the pickled TASTY
        # bytes, stable per quote-site), so a macro that expands many times unpickles
        # each of its quotes once per run rather than once per expansion.
        QuotesCache.init(start)
        # `this` must be unchecked for safe initialization because by being passed to setRun during
        # initialization, it is not yet considered fully initialized by the initialization checker
        start.setRun(self: @unchecked)

    private var myCtx: Context := rootContext(using ictx)

    witness def runContext[Dummy_so_its_a_def]: Context = myCtx
    """ The context created for this run"""

object Run:
    case class SubPhase(name: String):
        override def toString: String = name

    open class SubPhases(open val phase: Phase):
        require(phase.exists)

        private def baseName: String =
            match phase:
            case (phase: MegaPhase): phase.shortPhaseName
            case phase: phase.phaseName

        open val all = IArray.`from`(phase.subPhases.map(sub => s"{baseName}[{sub}]"))

        open def next(using Context): Option[SubPhases] =
            next0 = phase.megaPhase.next.megaPhase
            if next0.exists: Some(SubPhases(next0)) else: `None`

        open def size: Int = all.size
        open def subPhase(index: Int) = if index < all.size: all(index) else: baseName

    private class Progress(cb: ProgressCallback, private val run: Run, val initialTraversals: Int):
        from cb export cancel, isCancelled
        var totalTraversals: Int := initialTraversals  # track how many phases we expect to run
        var currentUnitCount: Int := 0  # current unit count in the current (sub)phase
        var currentLateUnitCount: Int := 0  # current late unit count
        var completedTraversalCount: Int := 0  # completed traversals over all files
        var currentCompletedSubtraversalCount: Int := 0  # completed subphases in the current phase
        var seenPhaseCount: Int := 0  # how many phases we've seen so far
        private var currPhase: Phase := uninitialized  # initialized by enterPhase
        private var subPhases: SubPhases := uninitialized  # initialized by enterPhase
        private var currPhaseName: String := uninitialized  # initialized by enterPhase
        private var nextPhaseName: String := uninitialized  # initialized by enterPhase

        def enterPhase(newPhase: Phase)(using Context): Unit =
            """ Enter into a new real phase, setting the current and next (sub)phases"""
            if newPhase `ne` currPhase:
                currPhase := newPhase
                subPhases := SubPhases(newPhase)
                tickSubphase()

        def canAdvanceSubPhase: Boolean = currentCompletedSubtraversalCount + 1 < subPhases.size

        def tickSubphase()(using Context): Unit =
            """ Compute the current (sub)phase name and next (sub)phase name"""
            index = currentCompletedSubtraversalCount
            s = subPhases
            currPhaseName := s.subPhase(index)
            nextPhaseName :=
                if index + 1 < s.all.size: s.subPhase(index + 1)
                else:
                    match s.next:
                    case `None`: "<end>"
                    case Some(next0): next0.subPhase(0)
            if seenPhaseCount > 0: refreshProgress()

        private def currentProgress(): Int =
            """ Counts the number of completed full traversals over files, plus the number of units in the current phase"""
            completedTraversalCount * work() + currentUnitCount + currentLateUnitCount

        private def totalProgress(): Int =
            """Total progress is computed as the sum of
               - the number of traversals we expect to make over all files
               - the number of late compilations
            """
            totalTraversals * work() + run.lateFiles.size

        private def work(): Int = run.files.size

        private def requireInitialized(): Unit =
            require((currPhase: Phase | Null) != None, "enterPhase was not called")

        def checkCancellation(): Boolean =
            if Thread.interrupted(): cancel()
            isCancelled()

        def tryEnterUnit(unit: CompilationUnit): Boolean =
            """ trace that we are beginning a unit in the current (sub)phase, unless cancelled"""
            if checkCancellation(): False
            else:
                requireInitialized()
                cb.informUnitStarting(currPhaseName, unit)
                True

        def refreshProgress()(using Context): Unit =
            """ trace the current progress out of the total, in the current (sub)phase, reporting the next (sub)phase"""
            requireInitialized()
            total = totalProgress()
            if total > 0 and not cb.progress(currentProgress(), total, currPhaseName, nextPhaseName): cancel()

    extension (run: Run | Null):
        def enterUnit(unit: CompilationUnit)(using Context): Boolean =
            """ record that the current phase has begun for the compilation unit of the current Context"""
            if run != None: run.didEnterUnit(unit) else: True
        # don't check cancellation if we're not tracking progress

        def enterRegion()(using Context): Boolean =
            """ check progress cancellation, true if not cancelled"""
            if run != None: run.canProgress() else: True
        # don't check cancellation if we're not tracking progress

        def advanceUnit()(using Context): Unit =
            """ advance the unit count and record progress in the current phase"""
            if run != None: run.doAdvanceUnit()

        def enterNextSubphase()(using Context): Unit =
            """ if there exists another subphase, switch to it and record progress"""
            if run != None: run.tryAdvanceSubPhase()

        def advanceLate()(using Context): Unit =
            """ advance the late count and record progress in the current phase"""
            if run != None: run.doAdvanceLate()

        def enrichedErrorMessage: Boolean = if run == None: False else: run.myEnrichedErrorMessage

        def enrichErrorMessage(errorMessage: String)(using Context): String =
            if run == None: report.enrichErrorMessage(errorMessage)
            else if not run.enrichedErrorMessage:
                run.myEnrichedErrorMessage := True
                report.enrichErrorMessage(errorMessage)
            else: errorMessage

        def doNotEnrichErrorMessage: Unit = if run != None: run.myEnrichedErrorMessage := True
