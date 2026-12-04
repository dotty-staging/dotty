# package dotty.tools
# package dotc
# package transform
from .core import *
from .Contexts import *
from .Decorators import *
from .tasty import *
from .config.Printers import noPrinter, pickling
from .config import Feature
from java.io import PrintStream
from .io.FileWriters import TastyWriter
from .StdNames import nme, str
from .Periods import *
from .Phases import *
from .Symbols import *
from .Flags import Module
from .reporting import Message, Profile
from .collection import mutable
from .util.concurrent import Executor
from .compiletime import uninitialized
from .dotty.tools.io import AbstractFile, JarArchive, VirtualFile
from .dotty.tools.dotc.printing import OutlinePrinter
from scala.annotation import constructorOnly
from scala.concurrent import Promise
from .dotty.tools.dotc.transform.Pickler import *
from .dotty.tools.dotc.sbt.interfaces import IncrementalCallback
from .dotty.tools.dotc.sbt import asyncZincPhaseCompleted
from .dotty.tools.dotc.util import NoSourcePosition, SourcePosition
from .dotty.tools.dotc.util.chaining import *
from scala.concurrent import ExecutionContext
from java.util.concurrent.atomic import AtomicBoolean, AtomicReference
from java.nio.file import Files
from java.util import ConcurrentModificationException

object Pickler:
    val name: String = "pickler"
    val description: String = "generates TASTy info"

    inline val ParallelPickling = True
    """ If set, perform jump target compacting, position and comment pickling,
        as well as final assembly in parallel with downstream phases; force
        only in backend.
    """

    open class AsyncTastyHolder #[private]# (open val earlyOut: Option[AbstractFile], incCallback: IncrementalCallback | Null)(using @constructorOnly ex: ExecutionContext):
        """ Pipelining support. With `-Yearly-tasty-output`, TASTy files are written after the pickler,
            and zinc is notified via `apiPhaseCompleted` / `dependencyPhaseCompleted`. sbt can then start
            downstream projects while this compiler still runs.

            Signals (promises in this class):
            - TASTy written: by the async TASTy writer when it's done, on its executor.
            - API sent: by ExtractAPI, on the compiler thread.
            - Dependencies sent: by Inlining, on the compiler thread.

            The zinc callbacks run on the `ExecutionContext`:
            - `apiPhaseCompleted` once the API is sent and TASTy is written.
            - `dependencyPhaseCompleted` after that, once dependencies are sent.
            Both are skipped if a signal was canceled, there are errors, or units were suspended.

            At the end of the run: `cancel` completes signals that are still pending, since their
            phase may have been skipped (e.g., due to errors). A scheduled TASTy write is not
            canceled, we wait for it to complete.
            The `sync` method blocks until the two zinc callbacks (and therefore TASTy writing)
            are done. This ensures zinc has a consistent state when the compiler run ends.
        """
        import scala.concurrent.Future as StdFuture
        from scala.concurrent import Await
        from scala.concurrent.duration import Duration
        from .AsyncTastyHolder import Signal, State
        private var writeScheduled := False

        open def signalWriteScheduled(): Unit = writeScheduled := True
        """ Called by the pickler once the TASTy write is queued; `sync` then waits for it to finish."""

        open def cancel(): Unit =
            """ Stop waiting for work that will never happen. Called at the end of a run, which may not
                have reached the phases this work waits for, e.g. because of errors. A queued TASTy write is not
                canceled: zinc's callbacks depend on it, and it always completes.
            """
            if not writeScheduled: asyncTastyWritten.trySuccess(`None`)  # cancel the wait for TASTy writing
            if incCallback != None:
                # cancel the wait for API and dependencies
                asyncAPISent.trySuccess(Signal.Cancelled)
                asyncDependenciesSent.trySuccess(Signal.Cancelled)

        private val asyncTastyWritten = Promise[Option[AsyncTastyHolder.State]]()
        private val asyncAPISent = zincSignal()
        private val asyncDependenciesSent = zincSignal()

        private def zincSignal(): Promise[Signal] =  # no need to wait for Zinc
            if incCallback == None: Promise.successful(Signal.Done) else: Promise[Signal]()

        private def completeZincPhase(prev: StdFuture[Option[State]], sent: Promise[Signal], phase: String)(signal: => Unit)(using ExecutionContext): StdFuture[Option[State]] =
            """ Once `prev` completes and `sent` is signaled, tell Zinc that `phase` is complete."""
            prev.zipWith(sent.future): (optState, sentSignal) =>
                optState.map: state =>
                    if incCallback != None and sentSignal == Signal.Done and state.done and not state.hasErrors:
                        reporter = asyncZincPhaseCompleted(state.pending, phase)(signal)
                        State(hasErrors = reporter.hasErrors, done = True, pending = reporter.toBuffered)
                    else: state

        # `dependencyPhaseCompleted` waits for the dependencies, which are sent after the API
        private val backendFuture: StdFuture[Option[BufferingReporter]] =
            apiCompleted =
                completeZincPhase(asyncTastyWritten.future, asyncAPISent, "API")(incCallback.nn.apiPhaseCompleted())

            completeZincPhase(apiCompleted, asyncDependenciesSent, "Dependencies")(incCallback.nn.dependencyPhaseCompleted()).map:
                _.flatMap(_.pending)

        open def sync(): Option[BufferingReporter] =
            """ awaits the state of async TASTy operations indefinitely, returns optionally any buffered reports."""
            Await.result(backendFuture, Duration.Inf)

        open def signalAPISent(): Unit = if incCallback != None: asyncAPISent.trySuccess(Signal.Done)

        open def signalDependenciesSent(): Unit =
            if incCallback != None: asyncDependenciesSent.trySuccess(Signal.Done)

        open def signalAsyncTastyWritten()(using ctx: ReadOnlyContext): Unit =
            """ should only be called once"""
            done = not ctx.run.suspendedAtTyperPhase
            if done:
                try:
                    # when we are done, i.e. no suspended units,
                    # we should close the file system so it can be read in the same JVM process.
                    match earlyOut:
                    case Some(jar: JarArchive): jar.close()
                    case _: ()
                except Exception as ex: ctx.reporter.error(em"Error closing early output: {ex}")
            asyncTastyWritten.trySuccess:
                Some:
                    AsyncTastyHolder.State(
                        hasErrors = ctx.reporter.hasErrors,
                        done = done,
                        pending = ctx.reporter.toBuffered
                    )
        end signalAsyncTastyWritten
    end AsyncTastyHolder

    object AsyncTastyHolder:
        private class State(val hasErrors: Boolean, val done: Boolean, val pending: Option[BufferingReporter])
        """ The state after writing async tasty. Any errors should have been reported, or pending.
            if suspendedUnits is true, then we can't signal Zinc yet.
        """

        private enum Signal:
            case Done, Cancelled

        def init(using Context, ExecutionContext): AsyncTastyHolder =
            """Create a holder for Asynchronous state of early-TASTy operations.
               the `ExecutionContext` parameter is used to call into Zinc to signal
               that API and Dependency phases are complete.
            """
            AsyncTastyHolder(ctx.settings.XearlyTastyOutput.value, ctx.incCallback)

    def writeSigFilesAsync(tasks: List[(String, Array[Byte])], writer: EarlyFileWriter, async: AsyncTastyHolder)(using ctx: ReadOnlyContext): Unit =
        """ Asynchronously writes TASTy files to the destination -Yearly-tasty-output.
            If no units have been suspended, then we are "done", which enables Zinc to be signalled.

            If there are suspended units, (due to calling a macro defined in the same run), then the API is incomplete,
            so it would be a mistake to signal Zinc. This is a sensible default, because Zinc by default will ignore the
            signal if there are macros in the API.
            - See `sbt-test/pipelining/pipelining-scala-macro` for an example.

            TODO: The user can override this default behaviour in Zinc to always listen to the signal,
            (e.g. if they define the macro implementation in an upstream, non-pipelined project).
            - See `sbt-test/pipelining/pipelining-scala-macro-force` where we force Zinc to listen to the signal.
            If the user wants force early output to be written, then they probably also want to benefit from pipelining,
            which then makes suspension problematic as it increases compilation times.
            Proposal: perhaps we should provide a flag `-Ystrict-pipelining` (as an alternative to `-Yno-suspended-units`),
              which fails in the condition of definition of a macro where its implementation is in the same project.
              (regardless of if it is used); this is also more strict than preventing suspension at typer.
              The user is then certain that they are always benefitting as much as possible from pipelining.
        """
        try:
            try:
                for (internalName, pickled) in tasks:
                    val _ = writer.writeTasty(internalName, pickled)
            except Exception as ex: ctx.reporter.exception(em"writing TASTy to early output", ex)
            finally: writer.close()
        except Exception as ex: ctx.reporter.exception(em"closing early output writer", ex)
        finally: async.signalAsyncTastyWritten()

    open class EarlyFileWriter #[private]# (writer: TastyWriter):
        from writer export writeTasty, close

    object EarlyFileWriter:
        def apply(dest: AbstractFile)(using ReadOnlyContext): EarlyFileWriter =
            new EarlyFileWriter(TastyWriter(dest))

    sealed trait DelayedReporter:
        def hasErrors: Boolean
        def error(message: Context ?=> Message, position: SourcePosition): Unit
        def warning(message: Context ?=> Message, position: SourcePosition): Unit
        def log(message: String): Unit

        def toBuffered: Option[BufferingReporter] =
            match self:
            case (buffered: BufferingReporter): if buffered.hasReports: Some(buffered) else: `None`
            case (_: EagerReporter): `None`

        def error(message: Context ?=> Message): Unit = error(message, NoSourcePosition)
        def warning(message: Context ?=> Message): Unit = warning(message, NoSourcePosition)

        def exception(reason: Context ?=> Message, throwable: Throwable): Unit =
            error(local:
                trace = throwable.getStackTrace().mkString("\n  ")
                em"An unhandled exception was thrown in the compiler while\n  {reason.message}.\n{throwable}\n  {trace}"
            , NoSourcePosition)

    class EagerReporter(using captured: Context) extends DelayedReporter:
        private var _hasErrors := False
        def hasErrors: Boolean = _hasErrors

        def error(message: Context ?=> Message, position: SourcePosition): Unit =
            report.error(message, position)
            _hasErrors := True

        def warning(message: Context ?=> Message, position: SourcePosition): Unit =
            report.warning(message, position)

        def log(message: String): Unit = report.echo(message)

    enum Report:
        case Error(message: Context => Message, position: SourcePosition)
        case Warning(message: Context => Message, position: SourcePosition)
        case Log(message: String)

    class BufferingReporter extends DelayedReporter:
        # We optimise access to the buffered reports for the common case - that there are no warning/errors to report
        # We could use a listBuffer etc - but that would be extra allocation in the common case
        # buffered logs are updated atomically.

        private val _bufferedReports = AtomicReference(List.empty[Report])
        private val _hasErrors = AtomicBoolean(False)

        private def recordError(): Unit =
            """ Atomically record that an error occurred"""
            _hasErrors.set(True)

        private def recordReport(report: Report): Unit =
            """ Atomically add a report to the log"""
            _bufferedReports.getAndUpdate(report :: _)

        def resetReports(): List[Report] =
            """ atomically extract and clear the buffered reports, must only be called at a synchronization point."""
            curr = _bufferedReports.get()
            if curr.nonEmpty and not _bufferedReports.compareAndSet(curr, Nil):
                raise ConcurrentModificationException("concurrent modification of buffered reports")
            else: curr

        def hasErrors: Boolean = _hasErrors.get()
        def hasReports: Boolean = _bufferedReports.get().nonEmpty

        def error(message: Context ?=> Message, position: SourcePosition): Unit =
            recordReport(Report.Error(ctx => message(using ctx), position))
            recordError()

        def warning(message: Context ?=> Message, position: SourcePosition): Unit =
            recordReport(Report.Warning(ctx => message(using ctx), position))

        def log(message: String): Unit = recordReport(Report.Log(message))

    trait ReadOnlySettings:
        def jarCompressionLevel: Int
        def debug: Boolean

    trait ReadOnlyRun:
        def suspendedAtTyperPhase: Boolean

    trait ReadOnlyContext:
        val run: ReadOnlyRun
        val settings: ReadOnlySettings
        val reporter: DelayedReporter

    trait BufferedReadOnlyContext extends ReadOnlyContext:
        val reporter: BufferingReporter

    object ReadOnlyContext:
        def readSettings(using ctx: Context): ReadOnlySettings =
            new:
                val jarCompressionLevel = ctx.settings.XjarCompressionLevel.value
                val debug = ctx.settings.Ydebug.value

        def readRun(using ctx: Context): ReadOnlyRun =
            new:
                val suspendedAtTyperPhase = ctx.run.nn.suspendedAtTyperPhase

        def buffered(using Context): BufferedReadOnlyContext =
            new:
                val settings = readSettings
                val reporter = BufferingReporter()
                val run = readRun

        def eager(using Context): ReadOnlyContext =
            new:
                val settings = readSettings
                val reporter = EagerReporter()
                val run = readRun

open class Pickler extends Phase:
    """ This phase pickles trees"""
    from .ast.tpd import *
    private def doAsyncTasty(using Context): Boolean = ctx.run.nn.asyncTasty.isDefined
    private var fastDoAsyncTasty: Boolean := False
    override open def phaseName: String = Pickler.name
    override open def description: String = Pickler.description

    # No need to repickle trees coming from TASTY, however in the case that we need to write TASTy to early-output,
    # then we need to run this phase to send the tasty from compilation units to the early-output.
    override open def isRunnable(using Context): Boolean =
        (super.isRunnable or ctx.isBestEffort) and (not ctx.settings.fromTasty.value or doAsyncTasty)
        and (not ctx.usedBestEffortTasty or ctx.isBestEffort)

    # we do not want to pickle `.betasty` if do not plan to actually create the
    # betasty file (as signified by the -Ybest-effort option)

    # when `-Xjava-tasty` is set we actually want to run this phase on Java sources
    override open def skipIfJava(using Context): Boolean = False

    private def output(name: String, msg: String) =
        s = new PrintStream(name)
        s.print(msg)
        s.close

    # Maps that keep a record if -Ytest-pickler is set.
    private val beforePickling = mutable.Map.empty[ClassSymbol, String]
    private val printedTasty = mutable.Map.empty[ClassSymbol, String]
    private val pickledBytes = mutable.Map.empty[ClassSymbol, (CompilationUnit, Array[Byte])]

    private def dropCompanionModuleClasses(clss: List[ClassSymbol])(using Context): List[ClassSymbol] =
        """ Drop any elements of this list that are linked module classes of other elements in the list"""
        companionModuleClasses = clss.filterNot(_.`is`(Module)).map(_.linkedClass).filterNot(_.isAbsent())
        clss.filterNot(companionModuleClasses.contains)

    object serialized:
        """ Runs given functions with a scratch data block in a serialized fashion (i.e.
            inside a synchronized block). Scratch data is re-used between calls.
            Used to conserve on memory usage by avoiding to create scratch data for each
            pickled unit.
        """
        val scratch = new ScratchData
        private val buf = mutable.ListBuffer.empty[(String, Array[Byte])]

        def run(body: ScratchData => Array[Byte]): Array[Byte] =
            synchronized:
                scratch.reset()
                body(scratch)

        def commit(internalName: String, tasty: Array[Byte]): Unit =
            synchronized(buf += (internalName, tasty))

        def result(): List[(String, Array[Byte])] =
            synchronized:
                res = buf.toList
                buf.clear()
                res

    private val executor = Executor[Array[Byte]]()

    private def useExecutor(using Context) =
        Pickler.ParallelPickling and not ctx.isBestEffort and not ctx.settings.YtestPickler.value
        and not ctx.settings.YprintTasty.value

    private def printerContext(isOutline: Boolean)(using Context): Context =
        if isOutline: ctx.fresh.setPrinterFn(OutlinePrinter(_)) else: ctx

    private def runFromTasty(unit: CompilationUnit)(using Context): Unit =
        """ only ran under -Ypickle-write and -from-tasty"""
        pickled = unit.pickled
        for (cls, bytes) in pickled: serialized.commit(computeInternalName(cls), bytes())

    private def computeInternalName(cls: ClassSymbol)(using Context): String =
        if cls.`is`(Module): cls.binaryClassName.stripSuffix(str.MODULE_SUFFIX) else: cls.binaryClassName

    # This can be called inside a Future in a background thread, it must not capture a Context
    open def computePickled(pickler: TastyPickler, treePkl: TreePickler, tree: Tree, unit: CompilationUnit, internalName: String, attributes: Attributes, dropComments: Boolean #[ctx.settings.XdropComments.value]#): Array[Byte] =
        serialized.run: scratch =>
            treePkl.compactify(scratch)
            if tree.span.exists:
                PositionPickler.picklePositions(
                    pickler,
                    treePkl.buf.addrOfTree,
                    treePkl.treeAnnots,
                    treePkl.typeAnnots,
                    unit.source,
                    tree :: Nil,
                    scratch.positionBuffer,
                    scratch.pickledIndices
                )
            if not dropComments:
                CommentPickler.pickleComments(
                    pickler,
                    treePkl.buf.addrOfTree,
                    treePkl.docString,
                    tree,
                    scratch.commentBuffer
                )
            AttributePickler.pickleAttributes(attributes, pickler, scratch.attributeBuffer)
            pickled = pickler.assembleParts()

            def rawBytes =
                #[ not needed right now, but useful to print raw format. ]# pickled.iterator.grouped(10).toList.zipWithIndex.map:
                    case (row, i): s"{i}0: {row.mkString(" ")}"

            # println(i"rawBytes = \n$rawBytes%\n%") // DEBUG

            if fastDoAsyncTasty: serialized.commit(internalName, pickled)
            pickled

    #[protected]# open def run(using Context): Unit =
        unit = ctx.compilationUnit
        isBestEffort = ctx.reporter.errorsReported or ctx.usedBestEffortTasty
        pickling.println(i"unpickling in run {ctx.runId}")
        if ctx.settings.fromTasty.value:
            # skip the rest of the phase, as tasty is already "pickled",
            # however we still need to set up tasks to write TASTy to
            # early output when pipelining is enabled.
            if fastDoAsyncTasty: runFromTasty(unit)
            return ()
        for cls in dropCompanionModuleClasses(topLevelClasses(unit.tpdTree)):
            for tree in sliceTopLevel(unit.tpdTree, cls):
                if ctx.settings.YtestPickler.value:
                    beforePickling(cls) := tree.show(using printerContext(unit.typedAsJava))
                isJavaAttr = unit.isJava  # we must always set JAVAattr when pickling Java sources
                if isJavaAttr:
                    # assert that Java sources didn't reach Pickler without `-Xjava-tasty`.
                    assert(ctx.settings.XjavaTasty.value, "unexpected Java source file without -Xjava-tasty")
                isOutline = isJavaAttr  # TODO: later we may want outline for Scala sources too

                attributes =
                    Attributes(
                        sourceFile = unit.source.pathRelativeToSourceRoot,
                        scala2StandardLibrary = Feature.shouldBehaveAsScala2,
                        explicitNulls = ctx.settings.YexplicitNulls.value,
                        captureChecked = Feature.ccEnabled,
                        withPureFuns = Feature.pureFunsEnabled,
                        isJava = isJavaAttr,
                        isOutline = isOutline,
                        isMagic = Feature.magicEnabled
                    )

                pickler = new TastyPickler(cls, isBestEffortTasty = isBestEffort)
                treePkl = new TreePickler(pickler, attributes)

                successful =
                    try:
                        treePkl.pickle(tree :: Nil)
                        True
                    except Exception as _ex_ :
                        match _ex_ :
                        case (ex: Exception) if ctx.isBestEffort:
                            report.bestEffortError(ex, "Some best-effort tasty files will not be generated.")
                            False
                        case _: raise

                Profile.current.recordTasty(treePkl.buf.length)
                internalName = if fastDoAsyncTasty: computeInternalName(cls) else: ""
                if successful:
                    dropComments = ctx.settings.XdropComments.value

                    # must not depend on a Context as it's passed to the executor, so we fetch settings before
                    def doComputePickled() =
                        computePickled(pickler, treePkl, tree, unit, internalName, attributes, dropComments)

                    val demandPickled: () => Array[Byte] =
                        """ A function that returns the pickled bytes. Depending on `Pickler.ParallelPickling`
                            either computes the pickled data in a future or eagerly before constructing the
                            function value.
                        """
                        if useExecutor:
                            futurePickled = executor.schedule(doComputePickled)
                            () => futurePickled.force.get
                        else:
                            pickled = doComputePickled()
                            if ctx.settings.YprintTasty.value or pickling != noPrinter:
                                println(i"**** pickled info of {cls}")
                                println:
                                    TastyPrinter.showContents(pickled, ctx.settings.color.value == "never", isBestEffortTasty = False)
                                println(i"**** end of pickled info of {cls}")
                            if ctx.settings.YtestPickler.value:
                                pickledBytes(cls) := (unit, pickled)
                                if ctx.settings.YtestPicklerCheck.value:
                                    printedTasty(cls) :=
                                        TastyPrinter.showContents(pickled, noColor = True, isBestEffortTasty = False, testPickler = True)
                            () => pickled

                    unit.pickled += (cls, demandPickled)

    override open def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        useExecutor = self.useExecutor
        asyncTasty = ctx.run.nn.asyncTasty
        if asyncTasty.isDefined: fastDoAsyncTasty := True

        val writeTask: Option[(AsyncTastyHolder, () => Unit)] =
            asyncTasty.traverse: async =>
                for out in async.earlyOut:
                    yield:
                        (async, () =>
                            witness val given_ReadOnlyContext: ReadOnlyContext =
                                if useExecutor: ReadOnlyContext.buffered else: ReadOnlyContext.eager

                            writer = Pickler.EarlyFileWriter(out)
                            writeSigFilesAsync(serialized.result(), writer, async)
                        )

        def runPhase(writeCB: (doWrite: () => Unit) => Unit) =
            super.runOn(units).tap: _ =>
                for (async, doWrite) in writeTask:
                    writeCB(doWrite)
                    async.signalWriteScheduled()

        result =
            if useExecutor:
                executor.start()
                # unless we redesign executor to have "Unit" schedule overload, we need some sentinel value.
                try:
                    runPhase: doWrite =>
                        executor.schedule: () =>
                            doWrite()
                            Array.emptyByteArray
                finally: executor.close()
            else: runPhase(_())

        if ctx.settings.YtestPickler.value:
            ctx2 =
                ctx.fresh.setSetting(ctx.settings.XreadComments, True).setSetting(
                    ctx.settings.YshowPrintErrors,
                    True
                )

            testUnpickler(using ctx2.setPeriod(Period(ctx.runId + 1, ctx.base.typerPhase.id)).addMode(Mode.ReadPositions))
        if ctx.isBestEffort:
            outpath =
                ctx.settings.outputDir.value.jpath.nn.toAbsolutePath.normalize.resolve("META-INF").resolve:
                    "best-effort"

            Files.createDirectories(outpath)
            BestEffortTastyWriter.write(outpath, result)
        result

    private def testUnpickler(using Context): Unit =
        pickling.println(i"testing unpickler at run {ctx.runId}")
        ctx.initialize()
        resolveCheck = ctx.settings.YtestPicklerCheck.value

        unpicklers =
            pickledBytes.traverse:
                case (cls, (unit, bytes)):
                    yield:
                        unpickler = new DottyUnpickler(new VirtualFile(unit.source.path, bytes), isBestEffortTasty = False)
                        unpickler.enter(roots = Set.empty)

                        optCheck =
                            if resolveCheck and unit.source.file != None:
                                resolved = unit.source.file.resolveSibling(s"{cls.name.mangledString}.tastycheck")
                                Option(resolved)
                            else: `None`

                        (cls, (unit, unpickler, optCheck))

        pickling.println("************* entered toplevel ***********")
        rootCtx = ctx
        for (cls, (unit, unpickler, optCheck)) in unpicklers:
            testJava = unit.typedAsJava
            if testJava:
                if unpickler.unpickler.nameAtRef.exists(_ == nme.FromJavaObject):
                    report.error(em"Pickled reference to FromJavaObject in Java defined {cls} in {cls.source}")
            unpickled = unpickler.rootTrees
            freshUnit = CompilationUnit(rootCtx.compilationUnit.source)
            freshUnit.needsCaptureChecking := unit.needsCaptureChecking
            freshUnit.knowsPureFuns := unit.knowsPureFuns
            match optCheck:
            case Some(check):
                from java.nio.charset.StandardCharsets import UTF_8
                checkContents = String(check.toByteArray, UTF_8)
                inContext(rootCtx.fresh.setCompilationUnit(freshUnit)):
                    testSamePrinted(printedTasty(cls), checkContents, cls, check)
            case `None`: ()
            inContext(printerContext(testJava)(using rootCtx.fresh.setCompilationUnit(freshUnit))):
                testSame(i"{unpickled}%\n%", beforePickling(cls), cls)

    private def testSame(unpickled: String, previous: String, cls: ClassSymbol)(using Context) =
        from java.nio.charset.StandardCharsets import UTF_8
        def normal(s: String) = new String(s.getBytes(UTF_8), UTF_8)
        unequal = unpickled.length() != previous.length() or normal(unpickled) != normal(previous)
        if unequal:
            output("before-pickling.txt", previous)
            output("after-pickling.txt", unpickled)
            #sys.process.Process("diff -u before-pickling.txt after-pickling.txt").!
            report.error:
                em"pickling difference for {cls} in {cls.source}, for details:\n                    |\n                    |  diff before-pickling.txt after-pickling.txt"
    end testSame

    private def testSamePrinted(printed: String, checkContents: String, cls: ClassSymbol, check: AbstractFile)(using Context): Unit =
        for lines in diff(printed, checkContents):
            output("after-printing.txt", printed)
            report.error:
                em"TASTy printer difference for {cls} in {cls.source}, did not match {check},\n                    |  output dumped in after-printing.txt, check diff with `git diff --no-index -- {check} after-printing.txt`\n                    |  actual output:\n                    |{lines}%\n%"

    private def diff(actual: String, expect: String): Option[Seq[String]] =
        """ Reuse diff logic from compiler/test/dotty/tools/vulpix/FileDiff.scala"""
        from scala.util import Using
        from scala.io import Source
        actualLines = Using(Source.fromString(actual))(_.getLines().toList).get
        expectLines = Using(Source.fromString(expect))(_.getLines().toList).get
        Option.when(not matches(actualLines, expectLines))(actualLines)

    private def matches(actual: String, expect: String): Boolean =
        from java.io import File
        actual1 = actual.stripLineEnd
        expect1 = expect.stripLineEnd
        # handle check file path mismatch on windows
        actual1 == expect1 or File.separatorChar == c'\\' and actual1.replace(c'\\', c'/') == expect1

    private def matches(actual: Seq[String], expect: Seq[String]): Boolean =
        actual.length == expect.length and actual.lazyZip(expect).forall(matches)
