# package dotty
# package tools
# package vulpix
from .dotc.reporting import TestReporter
from java.util.concurrent import ConcurrentLinkedDeque

class SummaryReport extends SummaryReporting:
    """ A summary report that logs to both stdout and the `TestReporter.logWriter`
        which outputs to a log file in `./testlogs/`
    """
    from scala.jdk.CollectionConverters import *
    private val failedTests = new ConcurrentLinkedDeque[FailedTestInfo]
    private val skippedTests = new ConcurrentLinkedDeque[FailedTestInfo]
    private val reproduceInstructions = new ConcurrentLinkedDeque[String]
    private var passed := 0
    private var failed := 0
    override def reportFailed(): Unit = failed += 1
    override def reportPassed(): Unit = passed += 1
    override def addFailedTest(msg: FailedTestInfo): Unit = failedTests.add(msg)
    override def addSkippedTest(msg: FailedTestInfo): Unit = skippedTests.add(msg)
    override def addReproduceInstruction(instr: String): Unit = reproduceInstructions.add(instr)

    override def echoSummary(): Unit =
        """ Both echoes the summary to stdout and prints to file"""
        rep = new StringBuilder
        if failed == 0 and failedTests.isEmpty:
            rep.append:
                s"{Console.BOLD}{Console.GREEN}== Vulpix Test Report: all {passed} suites passed ({skippedTests.size} skipped) =={Console.RESET}"
        else:
            rep.append:
                s"|{Console.BOLD}{Console.RED}\n            |================================================================================\n            |Vulpix Test Report\n            |================================================================================\n            |\n            |{passed} suites passed, {failed} failed, {passed + failed} total\n            |{Console.RESET}".stripMargin
            failedTests.asScala.map(x => s"    {x.title}{x.extra}\n").foreach(rep.append)
            TestReporter.writeFailedTests(failedTests.asScala.toList.map(_.title))
            if not skippedTests.isEmpty:
                rep.append("Skipped: " + skippedTests.asScala.map(_.title).mkString(", "))
        # If we're on the CI, we want reproduction instructions; otherwise, we just need a pointer to the log file.
        if Properties.isRunByCI:
            if not reproduceInstructions.isEmpty:
                rep += c'\n'
                reproduceInstructions.asScala.foreach(rep.append)
        else if failed > 0:
            rep.append(s"|\n            |--------------------------------------------------------------------------------\n            |Note - reproduction instructions have been dumped to log file:\n            |    {TestReporter.logPath}\n            |--------------------------------------------------------------------------------".stripMargin).append:
                c'\n'
        println(rep.toString)
        TestReporter.logPrintln(rep.toString)

    private def removeColors(msg: String): String = msg.replaceAll("\u001b\\[.*?m", "")

    override def echoToLog(it: Iterable[String]): Unit =
        it.foreach(msg => TestReporter.logPrint(removeColors(msg)))
        TestReporter.logFlush()
