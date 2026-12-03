# package dotty.tools.dotc.profile
from .Profiler import NoOpProfiler, RealProfiler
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
