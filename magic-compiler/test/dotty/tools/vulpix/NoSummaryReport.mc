# package dotty
# package tools
# package vulpix
from .dotc.reporting import TestReporter
from java.util.concurrent import ConcurrentLinkedDeque

class NoSummaryReport extends SummaryReporting:
    """ A summary report that doesn't do anything"""
    override def reportFailed(): Unit = ()
    override def reportPassed(): Unit = ()
    override def addFailedTest(msg: FailedTestInfo): Unit = ()
    override def addSkippedTest(msg: FailedTestInfo): Unit = ()
    override def addReproduceInstruction(instr: String): Unit = ()
    override def echoSummary(): Unit = ()
    override def echoToLog(it: Iterable[String]): Unit = ()
