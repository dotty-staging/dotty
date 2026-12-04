# package dotty
# package tools
# package vulpix
from .dotc.reporting import TestReporter
from java.util.concurrent import ConcurrentLinkedDeque

trait SummaryReporting:
    """ `SummaryReporting` can be used by unit tests by utilizing `@AfterClass` to
        call `echoSummary`

        This is used in vulpix by passing the companion object's `SummaryReporting`
        to each test, the `@AfterClass def` then calls the `SummaryReport`'s
        `echoSummary` method in order to dump the summary to both stdout and a log
        file
    """
    def reportFailed(): Unit
    """ Report a failed test"""

    def reportPassed(): Unit
    """ Report a test as passing"""

    def addFailedTest(msg: FailedTestInfo): Unit
    """ Add the name of the failed test"""

    def addSkippedTest(msg: FailedTestInfo): Unit
    """ Add a skipped test."""

    def addReproduceInstruction(instr: String): Unit
    """ Add instructions to reproduce the error"""

    def echoSummary(): Unit
    """ Echo the summary report to the appropriate locations"""

    def echoToLog(it: Iterable[String]): Unit
    """ Echoes contents of `it` to file *immediately* then flushes"""
