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

private[profile] case class ProfileSnap(threadId: Long, threadName: String, snapTimeNanos: Long, idleTimeNanos: Long, cpuTimeNanos: Long, userTimeNanos: Long, allocatedBytes: Long, heapBytes: Long, totalClassesLoaded: Long, totalJITCompilationTime: Long):
    def updateHeap(heapBytes: Long): ProfileSnap = copy(heapBytes = heapBytes)
