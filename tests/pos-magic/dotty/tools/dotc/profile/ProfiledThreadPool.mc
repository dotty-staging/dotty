# package dotty.tools.dotc.profile
from java.util.concurrent import *
from java.util.concurrent.atomic import AtomicInteger
from .dotty.tools.dotc.core.Phases import Phase
from java.util.concurrent.ThreadPoolExecutor import CallerRunsPolicy

object ProfiledThreadPool:
    def newExecutor(phase: Phase, profiler: Profiler, nThreads: Int, maxQueueSize: Int, shortId: String): ThreadPoolExecutor =
        factory =
            match profiler:
            case NoOpProfiler: new ThreadPoolFactory(phase)
            case (r: RealProfiler): new ProfilingThreadPoolFactory(phase, r)

        factory.newBoundedQueueFixedThreadPool(nThreads, maxQueueSize, shortId)

private[profile] open class ThreadPoolFactory(phase: Phase):
    private val baseGroup = new ThreadGroup(s"dotc-{phase.phaseName}")

    open def newBoundedQueueFixedThreadPool(nThreads: Int, maxQueueSize: Int, shortId: String): ThreadPoolExecutor =
        threadFactory = new CommonThreadFactory(shortId)
        #like Executors.newFixedThreadPool
        new ThreadPoolExecutor(
            nThreads,
            nThreads,
            (0: Long),
            TimeUnit.MILLISECONDS,
            new ArrayBlockingQueue[Runnable](maxQueueSize),
            threadFactory,
            new CallerRunsPolicy
        )

    private def childGroup(name: String) = new ThreadGroup(baseGroup, name)
    # Invoked when a new `Worker` is created, see `CommonThreadFactory.newThread`
    #[protected]# open def wrapWorker(worker: Runnable, shortId: String): Runnable = worker

    #[protected]# class CommonThreadFactory(shortId: String) extends ThreadFactory:
        private val group: ThreadGroup = childGroup(shortId)
        private val threadNumber: AtomicInteger = new AtomicInteger(1)
        private val namePrefix = s"{baseGroup.getName}-{shortId}-"

        # Invoked by the `ThreadPoolExecutor` when creating a new worker thread. The argument
        # runnable is the `Worker` (which extends `Runnable`). Its `run` method gets tasks from
        # the thread pool and executes them (on the thread created here).
        override def newThread(worker: Runnable): Thread =
            wrapped = wrapWorker(worker, shortId)
            val t: Thread = new Thread(group, wrapped, namePrefix + threadNumber.getAndIncrement, 0)
            if (not t.isDaemon): t.setDaemon(True)
            if (t.getPriority != Thread.NORM_PRIORITY): t.setPriority(Thread.NORM_PRIORITY)
            t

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
