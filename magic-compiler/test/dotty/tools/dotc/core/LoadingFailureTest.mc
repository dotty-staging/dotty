# package dotty.tools.dotc.core
from java.io import IOException
from scala.collection import mutable
from .dotty.tools import DottyTest
from .dotty.tools.dotc.reporting.Diagnostic import LoadingError
from .dotty.tools.dotc.reporting import ExploringReporter, StoreReporter
from .Contexts import *
from .Flags import *
from .Names import *
from .Scopes import *
from .Symbols import *
from .org.junit.Assert import *
from .org.junit import Test

class LoadingFailureTest extends DottyTest:
    private class FailingLoader(message: String) extends SymbolLoader:
        var attempts := 0

        def doComplete(root: SymDenotations.SymDenotation)(using Context): Unit =
            attempts += 1
            raise new IOException(message)

        def compilationUnitInfo: CompilationUnitInfo | Null = None
        def description(using Context): String = "failing test loader"

    private case class FailedLoad(loader: FailingLoader, cls: ClassSymbol, moduleClass: ClassSymbol)

    private def newOwner(name: String)(using Context): ClassSymbol =
        newCompleteClassSymbol(defn.EmptyPackageClass, typeName(name), EmptyFlags, defn.ObjectType :: Nil, newScope).entered

    private def enterClassAndCompanion(owner: ClassSymbol, name: String, loader: SymbolLoader)(using Context): (ClassSymbol, ClassSymbol) =
        term = termName(name)
        SymbolLoaders.enterClassAndModule(owner, term, loader)
        cls = owner.unforcedDecls.lookup(term.toTypeName).asClass
        (cls, cls.scalacLinkedClass.asClass)

    private def newFailedLoad(ownerName: String, message: String = "broken binary")(using Context): FailedLoad =
        loader = new FailingLoader(message)
        val (cls, moduleClass) = enterClassAndCompanion(newOwner(ownerName), "Broken", loader)
        FailedLoad(loader, cls, moduleClass)

    private def takeLoadingErrors(reporter: StoreReporter)(using Context): List[LoadingError] =
        reporter.removeBufferedMessages.map:
            case (error: LoadingError): error
            case diagnostic:
                raise new AssertionError(s"unexpected {diagnostic.getClass.getSimpleName}: {diagnostic.message}")

    private def takeSingleLoadingError(reporter: StoreReporter)(using Context): LoadingError =
        errors = takeLoadingErrors(reporter)
        assertEquals(1, errors.size)
        errors.head

    private def retainingContext(reporter: StoreReporter)(using Context): Context =
        retained = ctx.retainedSymbolLoadingFailures
        failures = if retained == None: mutable.WeakHashMap.empty else: retained
        ctx.fresh.setReporter(reporter).setRetainedSymbolLoadingFailures(failures)

    @Test def `failed loads are not retained when retention is disabled`(): Unit =
        initialReporter = new StoreReporter(None)
        ctx :=
            ctx.fresh.addMode(Mode.Interactive).setReporter(initialReporter).setRetainedSymbolLoadingFailures:
                None
        failed = newFailedLoad("UnretainedOwner")
        assertTrue(failed.cls.isAbsent())
        initialDiagnostics = initialReporter.removeBufferedMessages
        assertEquals(1, initialDiagnostics.size)
        assertFalse(initialDiagnostics.head.isInstanceOf[LoadingError])
        assertNull(ctx.retainedSymbolLoadingFailures)
        replayReporter = new StoreReporter(None)
        ctx := retainingContext(replayReporter)
        assertTrue(failed.cls.isAbsent())
        assertTrue(replayReporter.removeBufferedMessages.isEmpty)
        assertEquals(1, failed.loader.attempts)

    @Test def `retained failure is not replayed outside the retaining context`(): Unit =
        initialReporter = new StoreReporter(None)
        ctx := retainingContext(initialReporter)
        failed = newFailedLoad("DisabledReplayOwner")
        assertTrue(failed.cls.isAbsent())
        takeSingleLoadingError(initialReporter)
        replayReporter = new StoreReporter(None)
        ctx := ctx.fresh.setReporter(replayReporter).setRetainedSymbolLoadingFailures(None)
        assertTrue(failed.cls.isAbsent())
        assertTrue(replayReporter.removeBufferedMessages.isEmpty)
        assertEquals(1, failed.loader.attempts)

    @Test def `forcing a failed load reports a non-sticky error`(): Unit =
        reporter = new StoreReporter(None)
        ctx := retainingContext(reporter)
        failed = newFailedLoad("NonStickyOwner")
        assertFalse(failed.cls.isAbsent(canForce = False))
        assertEquals(0, failed.loader.attempts)
        assertTrue(takeLoadingErrors(reporter).isEmpty)
        assertTrue(failed.cls.isAbsent())
        takeSingleLoadingError(reporter)
        assertFalse(reporter.hasStickyErrors)
        assertEquals(1, failed.loader.attempts)

    @Test def `failed load is attempted once for a class and its companion`(): Unit =
        reporter = new StoreReporter(None)
        ctx := retainingContext(reporter)
        failed = newFailedLoad("SingleAttemptOwner")
        assertTrue(failed.cls.isAbsent())
        takeSingleLoadingError(reporter)
        assertTrue(failed.cls.isAbsent())
        assertTrue(failed.moduleClass.isAbsent())
        assertTrue(takeLoadingErrors(reporter).isEmpty)
        assertEquals(1, failed.loader.attempts)

    @Test def `class and companion replay the same load failure`(): Unit =
        classReporter = new StoreReporter(None)
        ctx := retainingContext(classReporter)
        failed = newFailedLoad("CompanionOwner")
        assertTrue(failed.cls.isAbsent())
        classError = takeSingleLoadingError(classReporter)
        companionReporter = new StoreReporter(None)
        ctx := retainingContext(companionReporter)
        assertTrue(failed.moduleClass.isAbsent())
        companionError = takeSingleLoadingError(companionReporter)
        assertSame(classError.failure, companionError.failure)
        assertEquals(1, failed.loader.attempts)

    @Test def `failed load is reported again in a later run`(): Unit =
        reporter = new StoreReporter(None)
        ctx := retainingContext(reporter)
        failed = newFailedLoad("LaterRunOwner")
        assertTrue(failed.cls.isAbsent())
        initialError = takeSingleLoadingError(reporter)
        ctx := ctx.fresh.setPeriod(Periods.Period(ctx.runId + 1, ctx.phaseId))
        assertTrue(failed.cls.isAbsent())
        nextRunError = takeSingleLoadingError(reporter)
        assertSame(initialError.failure, nextRunError.failure)
        assertEquals(1, failed.loader.attempts)

    @Test def `failed load survives a context base reset`(): Unit =
        initialReporter = new StoreReporter(None)
        ctx := retainingContext(initialReporter)
        failed = newFailedLoad("ResetOwner")
        assertTrue(failed.cls.isAbsent())
        initialError = takeSingleLoadingError(initialReporter)
        ctx.base.reset()
        replayReporter = new StoreReporter(None)
        ctx := ctx.fresh.setReporter(replayReporter)
        assertTrue(failed.moduleClass.isAbsent(canForce = False))
        assertTrue(takeLoadingErrors(replayReporter).isEmpty)
        assertTrue(failed.moduleClass.isAbsent())
        replayedError = takeSingleLoadingError(replayReporter)
        assertSame(initialError.failure, replayedError.failure)
        assertEquals(1, failed.loader.attempts)

    @Test def `markAbsent preserves an existing load failure`(): Unit =
        initialReporter = new StoreReporter(None)
        ctx := retainingContext(initialReporter)
        failed = newFailedLoad("AbsentOwner")
        assertTrue(failed.cls.isAbsent())
        initialError = takeSingleLoadingError(initialReporter)
        failed.cls.denot.markAbsent()
        replayReporter = new StoreReporter(None)
        ctx := retainingContext(replayReporter)
        assertTrue(failed.cls.isAbsent())
        replayedError = takeSingleLoadingError(replayReporter)
        assertSame(initialError.failure, replayedError.failure)

    @Test def `exploring reporter can report a failure again after reset`(): Unit =
        reporter = new ExploringReporter
        ctx := retainingContext(reporter)
        failed = newFailedLoad("ExploringOwner")
        assertTrue(failed.cls.isAbsent())
        assertEquals(1, reporter.pendingMessages.size)
        reporter.reset()
        assertTrue(failed.cls.isAbsent())
        takeSingleLoadingError(reporter)
        assertEquals(1, failed.loader.attempts)

    @Test def `distinct same-message failures are both reported`(): Unit =
        reporter = new StoreReporter(None)
        ctx := retainingContext(reporter)
        first = newFailedLoad("FirstOwner", "same failure")
        second = newFailedLoad("SecondOwner", "same failure")
        assertTrue(first.cls.isAbsent())
        assertTrue(second.cls.isAbsent())
        errors = takeLoadingErrors(reporter)
        assertEquals(2, errors.size)
        assertNotSame(errors.head.failure, errors.last.failure)
        assertEquals(1, first.loader.attempts)
        assertEquals(1, second.loader.attempts)
