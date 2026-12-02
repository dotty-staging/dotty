# package dotty.tools.dotc.profile
from scala.annotation import *
from java.io import FileWriter, PrintWriter
from java.nio.file import Paths
from java.lang.management import ManagementFactory, GarbageCollectorMXBean, RuntimeMXBean, MemoryMXBean, ClassLoadingMXBean, CompilationMXBean
from java.util.concurrent import TimeUnit
from java.util.concurrent.atomic import AtomicInteger
from javax.management.openmbean import CompositeData
from javax.management import Notification, NotificationEmitter, NotificationListener
from .dotty.tools.dotc.core.Phases import Phase
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc import CompilationUnit
from .dotty.tools.dotc.core.Types import Type
from .dotty.tools.dotc.core.Symbols import Symbol, NoSymbol
from .dotty.tools.dotc.core import Flags
from .dotty.tools.io import AbstractFile
from .annotation.internal import sharable
from .dotty.tools.dotc.core.Periods import InitialRunId
from scala.collection.mutable import UnrolledBuffer
from scala.jdk.CollectionConverters import *

object Profiler:
    def apply()(using Context): Profiler =
        if (not ctx.settings.YprofileEnabled.value): NoOpProfiler
        else:
            reporter =
                if (ctx.settings.YprofileDestination.value != ""):
                    new StreamProfileReporter(new PrintWriter(new FileWriter(ctx.settings.YprofileDestination.value, True)))
                else: ConsoleProfileReporter

            new RealProfiler(reporter)

    def NoOp: Profiler = NoOpProfiler
    private[profile] val emptySnap: ProfileSnap = ProfileSnap(0, "", 0, 0, 0, 0, 0, 0, 0, 0)

private[profile] case class GcEventData(pool: String, reportTimeNs: Long, gcStartMillis: Long, gcEndMillis: Long, durationMillis: Long, name: String, action: String, cause: String, threads: Long):
    val endNanos: Long = System.nanoTime()

private[profile] case class ProfileSnap(threadId: Long, threadName: String, snapTimeNanos: Long, idleTimeNanos: Long, cpuTimeNanos: Long, userTimeNanos: Long, allocatedBytes: Long, heapBytes: Long, totalClassesLoaded: Long, totalJITCompilationTime: Long):
    def updateHeap(heapBytes: Long): ProfileSnap = copy(heapBytes = heapBytes)

private[profile] case class ProfileRange(start: ProfileSnap, end: ProfileSnap, phase: Phase, purpose: String, taskCount: Int, thread: Thread):
    def allocatedBytes: Long = end.allocatedBytes - start.allocatedBytes
    def userNs: Long = end.userTimeNanos - start.userTimeNanos
    def cpuNs: Long = end.cpuTimeNanos - start.cpuTimeNanos
    def idleNs: Long = end.idleTimeNanos - start.idleTimeNanos
    def runNs: Long = end.snapTimeNanos - start.snapTimeNanos
    private def toMillis(ns: Long) = ns / 1000000.0
    private def toMegaBytes(bytes: Long) = bytes / 1000000.0
    def wallClockTimeMillis: Double = toMillis(end.snapTimeNanos - start.snapTimeNanos)
    def idleTimeMillis: Double = toMillis(end.idleTimeNanos - start.idleTimeNanos)
    def cpuTimeMillis: Double = toMillis(end.cpuTimeNanos - start.cpuTimeNanos)
    def userTimeMillis: Double = toMillis(end.userTimeNanos - start.userTimeNanos)
    def allocatedMB: Double = toMegaBytes(end.allocatedBytes - start.allocatedBytes)
    def retainedHeapMB: Double = toMegaBytes(end.heapBytes - start.heapBytes)

private opaque type TracedEventId <: String = String

private object TracedEventId:
    def apply(stringValue: String): TracedEventId = stringValue
    val Empty: TracedEventId = ""

sealed trait Profiler:
    def finished(): Unit

    inline def onPhase[T](phase: Phase)(inline body: T): T =
        val (event, snapshot) = beforePhase(phase)
        try: body
        finally: afterPhase(event, phase, snapshot)

    #[protected]# val EmptyPhaseEvent = (TracedEventId.Empty, Profiler.emptySnap)
    #[protected]# def beforePhase(phase: Phase): (TracedEventId, ProfileSnap) = EmptyPhaseEvent

    #[protected]# def afterPhase(event: TracedEventId, phase: Phase, profileBefore: ProfileSnap): Unit =
        ()

    inline def onUnit[T](phase: Phase, unit: CompilationUnit)(inline body: T): T =
        event = beforeUnit(phase, unit)
        try: body
        finally: afterUnit(event)

    #[protected]# def beforeUnit(phase: Phase, unit: CompilationUnit): TracedEventId =
        TracedEventId.Empty

    #[protected]# def afterUnit(event: TracedEventId): Unit = ()

    inline def onTypedDef[T](sym: Symbol)(inline body: T): T =
        event = beforeTypedDef(sym)
        try: body
        finally: afterTypedDef(event)

    #[protected]# def beforeTypedDef(sym: Symbol): TracedEventId = TracedEventId.Empty
    #[protected]# def afterTypedDef(token: TracedEventId): Unit = ()

    inline def onImplicitSearch[T](pt: Type)(inline body: T): T =
        event = beforeImplicitSearch(pt)
        try: body
        finally: afterImplicitSearch(event)

    #[protected]# def beforeImplicitSearch(pt: Type): TracedEventId = TracedEventId.Empty
    #[protected]# def afterImplicitSearch(event: TracedEventId): Unit = ()

    inline def onInlineCall[T](inlineSym: Symbol)(inline body: T): T =
        event = beforeInlineCall(inlineSym)
        try: body
        finally: afterInlineCall(event)

    #[protected]# def beforeInlineCall(inlineSym: Symbol): TracedEventId = TracedEventId.Empty
    #[protected]# def afterInlineCall(event: TracedEventId): Unit = ()

    inline def onCompletion[T](root: Symbol, associatedFileName: => Option[String])(inline body: T): T =
        val (event, completionName) = beforeCompletion(root, associatedFileName)
        try: body
        finally: afterCompletion(event, completionName)

    #[protected]# val EmptyCompletionEvent = (TracedEventId.Empty, "")

    #[protected]# def beforeCompletion(root: Symbol, associatedFileName: => Option[String]): (TracedEventId, String) =
        EmptyCompletionEvent

    #[protected]# def afterCompletion(event: TracedEventId, completionName: String): Unit = ()

private[profile] object NoOpProfiler extends Profiler:
    override def finished(): Unit = ()

private[profile] object RealProfiler:
    private val runtimeMx: RuntimeMXBean = ManagementFactory.getRuntimeMXBean
    private val memoryMx: MemoryMXBean = ManagementFactory.getMemoryMXBean

    private val gcMx: List[GarbageCollectorMXBean] =
        ManagementFactory.getGarbageCollectorMXBeans.asScala.toList

    private val classLoaderMx: ClassLoadingMXBean = ManagementFactory.getClassLoadingMXBean
    private val compileMx: CompilationMXBean = ManagementFactory.getCompilationMXBean
    private val threadMx: ExtendedThreadMxBean = ExtendedThreadMxBean.proxy
    if (threadMx.isThreadCpuTimeSupported): threadMx.setThreadCpuTimeEnabled(True)
    private val idGen = new AtomicInteger

    @nowarn("cat=deprecation") private[profile] def snapThread(idleTimeNanos: Long): ProfileSnap =
        current = Thread.currentThread()
        ProfileSnap(
            threadId = current.getId,
            threadName = current.getName,
            snapTimeNanos = System.nanoTime(),
            idleTimeNanos = idleTimeNanos,
            cpuTimeNanos = threadMx.getCurrentThreadCpuTime,
            userTimeNanos = threadMx.getCurrentThreadUserTime,
            allocatedBytes = threadMx.getThreadAllocatedBytes(Thread.currentThread().getId),
            heapBytes = readHeapUsage(),
            totalClassesLoaded = classLoaderMx.getTotalLoadedClassCount,
            totalJITCompilationTime = compileMx.getTotalCompilationTime
        )

    private def readHeapUsage() = RealProfiler.memoryMx.getHeapMemoryUsage.getUsed

private[profile] open class RealProfiler(reporter: ProfileReporter)(using Context) extends Profiler, NotificationListener:
    open val id: Int = RealProfiler.idGen.incrementAndGet()
    private val mainThread = Thread.currentThread()
    private val gcEvents = UnrolledBuffer[GcEventData]()
    private var nextAfterUnitSnap: Long := System.nanoTime()
    private inline val GcThreadId = "GC"

    enum Category:
        def name: String = self.toString.toLowerCase()
        case Run, Phase, File, TypeCheck, Implicit, Inline, Completion

    private[profile] open val chromeTrace =
        if ctx.settings.YprofileTrace.isDefault: None
        else:
            filename = ctx.settings.YprofileTrace.value
            # Compilation units requiring multi-stage compilation (macros) would create a new profiler instances
            # We need to store the traces in the separate file to prevent overriding its content.
            # Alternatives: sharing ChromeTrace instance between all runs / manual concatation after all runs are done
            # FIXME: The first assigned runId is equal to 2 instead of 1 (InitialRunId).
            # Fix me when bug described in Compiler.runId is resolved by removing +/- 1 adjustments
            suffix = if ctx.runId > InitialRunId + 1: s".{ctx.runId - 1}" else: ""
            ChromeTrace(Paths.get(s"{filename}{suffix}"))

    private val compilerRunEvent: TracedEventId = traceDurationStart(Category.Run, s"scalac-{id}")

    open def completeBackground(threadRange: ProfileRange): Unit =
        reporter.reportBackground(self, threadRange)

    open def outDir: AbstractFile = ctx.settings.outputDir.value

    @nowarn private def doGC(): Unit =
        System.gc()
        System.runFinalization()

    RealProfiler.gcMx.foreach:
        case (emitter: NotificationEmitter): emitter.addNotificationListener(self, None, None)
        case gc: println(s"Cant connect gcListener to {gc.getClass}")
    reporter.header(self)

    override open def finished(): Unit =
        #we may miss a GC event if gc is occurring as we call this
        RealProfiler.gcMx.foreach:
            case (emitter: NotificationEmitter): emitter.removeNotificationListener(self)
            case gc: ()
        reporter.close(self)
        if chromeTrace != None:
            traceDurationEnd(Category.Run, compilerRunEvent)
            for gcEvent in gcEvents:
                durationNanos = TimeUnit.MILLISECONDS.toNanos(gcEvent.durationMillis)
                startNanos = gcEvent.endNanos - durationNanos
                chromeTrace.traceDurationEvent(gcEvent.name, startNanos, durationNanos, tid = GcThreadId)
            chromeTrace.close()

    override open def handleNotification(notification: Notification, handback: scala.Any): Unit =
        import java.lang.Long as jLong
        import java.lang.Integer as jInt
        reportNs = System.nanoTime()
        data = notification.getUserData
        tpe = notification.getType
        match data:
        case (cd: CompositeData) if tpe == "com.sun.management.gc.notification":
            name = cd.get("gcName").toString
            action = cd.get("gcAction").toString
            cause = cd.get("gcCause").toString
            info = cd.get("gcInfo").asInstanceOf[CompositeData]
            duration = info.get("duration").asInstanceOf[jLong].longValue()
            startTime = info.get("startTime").asInstanceOf[jLong].longValue()
            endTime = info.get("endTime").asInstanceOf[jLong].longValue()
            threads = info.get("GcThreadCount").asInstanceOf[jInt].longValue()
            gcEvent = GcEventData("", reportNs, startTime, endTime, duration, name, action, cause, threads)
            synchronized(gcEvents += gcEvent)
            reporter.reportGc(gcEvent)

    override open def afterPhase(event: TracedEventId, phase: Phase, snapBefore: ProfileSnap): Unit =
        assert(mainThread `eq` Thread.currentThread())
        initialSnap = RealProfiler.snapThread(0)
        if (ctx.settings.YprofileExternalTool.value.contains(phase.toString)):
            println("Profile hook stop")
            ExternalToolHook.after()

        finalSnap =
            if (ctx.settings.YprofileRunGcBetweenPhases.value.contains(phase.toString)):
                doGC()
                initialSnap.updateHeap(RealProfiler.readHeapUsage())
            else: initialSnap

        traceDurationEnd(Category.Phase, event)
        traceThreadSnapshotCounters()
        reporter.reportForeground(
            self,
            ProfileRange(snapBefore, finalSnap, phase, "", 0, Thread.currentThread)
        )

    override open def beforePhase(phase: Phase): (TracedEventId, ProfileSnap) =
        assert(mainThread `eq` Thread.currentThread())
        traceThreadSnapshotCounters()
        eventId = traceDurationStart(Category.Phase, escapeSpecialChars(phase.phaseName))
        if (ctx.settings.YprofileRunGcBetweenPhases.value.contains(phase.toString)): doGC()
        if (ctx.settings.YprofileExternalTool.value.contains(phase.toString)):
            println("Profile hook start")
            ExternalToolHook.before()
        (eventId, RealProfiler.snapThread(0))

    override open def beforeUnit(phase: Phase, unit: CompilationUnit): TracedEventId =
        assert(mainThread `eq` Thread.currentThread())
        if chromeTrace != None:
            traceThreadSnapshotCounters()
            traceDurationStart(Category.File, escapeSpecialChars(unit.source.name))
        else: TracedEventId.Empty

    override open def afterUnit(event: TracedEventId): Unit =
        assert(mainThread `eq` Thread.currentThread())
        if chromeTrace != None:
            traceDurationEnd(Category.File, event)
            traceThreadSnapshotCounters()

    private def traceThreadSnapshotCounters(initialSnap: => ProfileSnap = RealProfiler.snapThread(0)): Unit =
        if chromeTrace != None and System.nanoTime() > nextAfterUnitSnap:
            snap = initialSnap
            chromeTrace.traceCounterEvent("allocBytes", "allocBytes", snap.allocatedBytes, processWide = False)
            chromeTrace.traceCounterEvent("heapBytes", "heapBytes", snap.heapBytes, processWide = True)
            chromeTrace.traceCounterEvent(
                "classesLoaded",
                "classesLoaded",
                snap.totalClassesLoaded,
                processWide = True
            )
            chromeTrace.traceCounterEvent(
                "jitCompilationTime",
                "jitCompilationTime",
                snap.totalJITCompilationTime,
                processWide = True
            )
            chromeTrace.traceCounterEvent("userTime", "userTime", snap.userTimeNanos, processWide = False)
            chromeTrace.traceCounterEvent("cpuTime", "cpuTime", snap.cpuTimeNanos, processWide = False)
            chromeTrace.traceCounterEvent("idleTime", "idleTime", snap.idleTimeNanos, processWide = False)
            nextAfterUnitSnap := System.nanoTime() + 10 * 1000 * 1000

    override open def beforeTypedDef(sym: Symbol): TracedEventId =
        traceDurationStart(Category.TypeCheck, symbolName(sym))

    override open def afterTypedDef(event: TracedEventId): Unit =
        traceDurationEnd(Category.TypeCheck, event)

    override open def beforeImplicitSearch(pt: Type): TracedEventId =
        traceDurationStart(Category.Implicit, s"?[{symbolName(pt.typeSymbol)}]", colour = "yellow")

    override open def afterImplicitSearch(event: TracedEventId): Unit =
        traceDurationEnd(Category.Implicit, event, colour = "yellow")

    override open def beforeInlineCall(inlineSym: Symbol): TracedEventId =
        traceDurationStart(Category.Inline, s"«{symbolName(inlineSym)}»", colour = "olive")

    override open def afterInlineCall(event: TracedEventId): Unit =
        traceDurationEnd(Category.Inline, event, colour = "olive")

    override open def beforeCompletion(root: Symbol, associatedFileName: => Option[String]): (TracedEventId, String) =
        if chromeTrace == None: EmptyCompletionEvent
        else:
            completionName = self.completionName(root)
            event = TracedEventId(associatedFileName.map(escapeSpecialChars).getOrElse(""))
            chromeTrace.traceDurationEventStart(Category.Completion.name, "↯", colour = "thread_state_sleeping")
            chromeTrace.traceDurationEventStart(Category.File.name, event)
            chromeTrace.traceDurationEventStart(Category.Completion.name, completionName)
            (event, completionName)

    override open def afterCompletion(event: TracedEventId, completionName: String): Unit =
        if chromeTrace != None:
            chromeTrace.traceDurationEventEnd(Category.Completion.name, completionName)
            chromeTrace.traceDurationEventEnd(Category.File.name, event)
            chromeTrace.traceDurationEventEnd(Category.Completion.name, "↯", colour = "thread_state_sleeping")

    private inline def traceDurationStart(category: Category, inline eventName: String, colour: String = ""): TracedEventId =
        if chromeTrace == None: TracedEventId.Empty
        else:
            event = TracedEventId(eventName)
            chromeTrace.traceDurationEventStart(category.name, event, colour)
            event

    private inline def traceDurationEnd(category: Category, event: TracedEventId, colour: String = ""): Unit =
        if chromeTrace != None: chromeTrace.traceDurationEventEnd(category.name, event, colour)

    private inline def escapeSpecialChars(value: String): String = JsonNameTransformer.encode(value)
    private def symbolName(sym: Symbol): String = escapeSpecialChars(s"{sym.showKind} {sym.showName}")

    private def completionName(root: Symbol): String =
        escapeSpecialChars:
            def isTopLevel = root.owner != NoSymbol and root.owner.`is`(Flags.Package)
            if root.`is`(Flags.Package) or isTopLevel: root.javaBinaryName
            else:
                enclosing = root.enclosingClass
                s"{enclosing.javaBinaryName}::{root.name}"

private[profile] enum EventType(name: String):
    # main thread with other tasks
    case MAIN extends EventType("main")
    # other task ( background thread)
    case BACKGROUND extends EventType("background")
    # total for compile
    case GC extends EventType("GC")

private[profile] sealed trait ProfileReporter:
    def reportBackground(profiler: RealProfiler, threadRange: ProfileRange): Unit
    def reportForeground(profiler: RealProfiler, threadRange: ProfileRange): Unit
    def reportGc(data: GcEventData): Unit
    def header(profiler: RealProfiler): Unit
    def close(profiler: RealProfiler): Unit

private[profile] object ConsoleProfileReporter extends ProfileReporter:
    @sharable private var totalAlloc := (0: Long)

    override def reportBackground(profiler: RealProfiler, threadRange: ProfileRange): Unit =
        reportCommon(EventType.BACKGROUND, profiler, threadRange)

    override def reportForeground(profiler: RealProfiler, threadRange: ProfileRange): Unit =
        reportCommon(EventType.MAIN, profiler, threadRange)

    @nowarn("cat=deprecation") private def reportCommon(tpe: EventType, profiler: RealProfiler, threadRange: ProfileRange): Unit =
        totalAlloc += threadRange.allocatedBytes
        println:
            s"{threadRange.phase.phaseName.replace(c',', c' ')},run ns = {threadRange.runNs},idle ns = {threadRange.idleNs},cpu ns = {threadRange.cpuNs},user ns = {threadRange.userNs},allocated = {threadRange.allocatedBytes},heap at end = {threadRange.end.heapBytes}, total allocated = {totalAlloc} "

    override def close(profiler: RealProfiler): Unit = ()

    override def header(profiler: RealProfiler): Unit =
        println(s"Profiler start ({profiler.id}) {profiler.outDir}")

    override def reportGc(data: GcEventData): Unit =
        println(s"Profiler GC reported {data.gcEndMillis - data.gcStartMillis}ms")

private[profile] open class StreamProfileReporter(out: PrintWriter) extends ProfileReporter:
    override open def header(profiler: RealProfiler): Unit =
        out.println(s"info, {profiler.id}, version, 2, output, {profiler.outDir}")
        out.println:
            s"header(main/background),startNs,endNs,runId,phaseId,phaseName,purpose,task-count,threadId,threadName,runNs,idleNs,cpuTimeNs,userTimeNs,allocatedByte,heapSize"
        out.println(s"header(GC),startNs,endNs,startMs,endMs,name,action,cause,threads")

    override open def reportBackground(profiler: RealProfiler, threadRange: ProfileRange): Unit =
        reportCommon(EventType.BACKGROUND, profiler, threadRange)

    override open def reportForeground(profiler: RealProfiler, threadRange: ProfileRange): Unit =
        reportCommon(EventType.MAIN, profiler, threadRange)

    @nowarn("cat=deprecation") private def reportCommon(tpe: EventType, profiler: RealProfiler, threadRange: ProfileRange): Unit =
        out.println:
            s"{tpe},{threadRange.start.snapTimeNanos},{threadRange.end.snapTimeNanos},{profiler.id},{threadRange.phase.id},{threadRange.phase.phaseName.replace(c',', c' ')},{threadRange.purpose},{threadRange.taskCount},{threadRange.thread.getId},{threadRange.thread.getName},{threadRange.runNs},{threadRange.idleNs},{threadRange.cpuNs},{threadRange.userNs},{threadRange.allocatedBytes},{threadRange.end.heapBytes} "

    override open def reportGc(data: GcEventData): Unit =
        duration = TimeUnit.MILLISECONDS.toNanos(data.gcEndMillis - data.gcStartMillis + 1)
        start = data.reportTimeNs - duration
        out.println:
            s"{EventType.GC},{start},{data.reportTimeNs},{data.gcStartMillis}, {data.gcEndMillis},{data.name},{data.action},{data.cause},{data.threads}"

    override open def close(profiler: RealProfiler): Unit =
        out.flush()
        out.close()
