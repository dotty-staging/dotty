# package dotty.tools.dotc.profile
from .Profiler import NoOpProfiler, RealProfiler
from java.util.concurrent import *
from java.util.concurrent.atomic import AtomicInteger
from .dotty.tools.dotc.core.Phases import Phase
from java.util.concurrent.ThreadPoolExecutor import CallerRunsPolicy

private[profile] class ProfilingThreadPoolFactory(phase: Phase, private val profiler: RealProfiler) extends ThreadPoolFactory(phase):
    override def newBoundedQueueFixedThreadPool(nThreads: Int, maxQueueSize: Int, shortId: String): ThreadPoolExecutor =
        threadFactory = new CommonThreadFactory(shortId)
        #like Executors.newFixedThreadPool
        new SinglePhaseInstrumentedThreadPoolExecutor(
            nThreads,
            nThreads,
            (0: Long),
            TimeUnit.MILLISECONDS,
            new ArrayBlockingQueue[Runnable](maxQueueSize),
            threadFactory
        )

    override #[protected]# def wrapWorker(worker: Runnable, shortId: String): Runnable =
        () =>
            data = new ThreadProfileData
            localData.set(data)
            profileStart = RealProfiler.snapThread(0)
            try: worker.run()
            finally:
                snap = RealProfiler.snapThread(data.idleNs)

                threadRange =
                    ProfileRange(profileStart, snap, phase, shortId, data.taskCount, Thread.currentThread())

                profiler.completeBackground(threadRange)

    private class ThreadProfileData:
        """data for thread run. Not threadsafe, only written from a single thread"""
        var firstStartNs := (0: Long)
        var taskCount := 0
        var idleNs := (0: Long)
        var runningNs := (0: Long)
        var lastStartNs := (0: Long)
        var lastEndNs := (0: Long)

    private val localData = new ThreadLocal[ThreadProfileData]

    private class SinglePhaseInstrumentedThreadPoolExecutor(corePoolSize: Int, maximumPoolSize: Int, keepAliveTime: Long, unit: TimeUnit, workQueue: BlockingQueue[Runnable], threadFactory: ThreadFactory) extends ThreadPoolExecutor(corePoolSize, maximumPoolSize, keepAliveTime, unit, workQueue, threadFactory, new CallerRunsPolicy):
        override def beforeExecute(t: Thread, r: Runnable): Unit =
            data = localData.get
            data.taskCount += 1
            now = System.nanoTime()
            if (data.firstStartNs == 0): data.firstStartNs := now else: data.idleNs += now - data.lastEndNs
            data.lastStartNs := now
            super.beforeExecute(t, r)

        override def afterExecute(r: Runnable, t: Throwable): Unit =
            now = System.nanoTime()
            data = localData.get
            data.lastEndNs := now
            data.runningNs += now - data.lastStartNs
            super.afterExecute(r, t)
