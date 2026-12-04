# package dotty.tools.dotc.profile
from .Profiler import NoOpProfiler, RealProfiler
from java.util.concurrent import *
from java.util.concurrent.atomic import AtomicInteger
from .dotty.tools.dotc.core.Phases import Phase
from java.util.concurrent.ThreadPoolExecutor import CallerRunsPolicy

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
