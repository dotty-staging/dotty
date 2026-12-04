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
