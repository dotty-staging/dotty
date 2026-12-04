# package dotty.tools.debug
from .com.sun.jdi import *
from .dotty import Properties
from .dotty.tools.dotc.reporting import TestReporter
from .dotty.tools.io import JFile
from .dotty.tools.vulpix import *
from .Status import Failure, Success, Timeout
from .org.junit import AfterClass
from .org.junit import Test
from java.util.concurrent import TimeoutException
from scala.concurrent.duration import *
from scala.util.control import NonFatal
from java.io import IOException

class DebugTests:
    from .DebugTests import *, witness *

    @Test def debug: Unit =
        witness val given_TestGroup: TestGroup = TestGroup("debug")
        CompilationTest.aggregateTests(compileFile("tests/debug-custom-args/eval-explicit-nulls.scala", TestConfiguration.explicitNullsOptions), compileFile("tests/debug-custom-args/eval-syntax.scala", TestConfiguration.oldSyntax), compileFilesInDir("tests/debug", TestConfiguration.defaultOptions)).checkDebug()

    # Separate group: compileFile derives the output directory from the group and file name,
    # so compiling eval-syntax.scala twice in the same group makes the parallel runs clash.
    @Test def debugNewSyntax: Unit =
        witness val given_TestGroup: TestGroup = TestGroup("debugNewSyntax")
        compileFile("tests/debug-custom-args/eval-syntax.scala", TestConfiguration.newSyntax).checkDebug()

object DebugTests extends ParallelTesting:
    override def debugMode = True

    extension (test: CompilationTest):
        private def checkDebug()(using SummaryReporting): {test} =
            from .test import *
            checkPass(new DebugTest(targets, times, threadLimit, shouldFail or shouldSuppressOutput))

    private class DebugTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends RunTest(testSources, times, threadLimit, suppressAllOutput):
        override def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable) =
            verifyDebug(testSource.outDir, testSource, countWarnings(reporters), reporters, logger)

        private def verifyDebug(dir: JFile, testSource: TestSource, warnings: Int, reporters: Seq[TestReporter], logger: LoggedRunnable) =
            checkFile = testSource.checkFile.getOrElse(raise new Exception("Missing check file")).toPath
            debugSteps = DebugStepAssert.parseCheckFile(checkFile)

            expressionEvaluator =
                ExpressionEvaluator(
                    testSource.sourceFiles,
                    testSource.flags,
                    testSource.runClassPath,
                    testSource.outDir
                )

            status =
                try:
                    debugMain(testSource.runClassPath, expressionEvaluator): (debugger, debuggee) =>
                        breakpoints =
                            debugSteps.map(_.step).collect:
                                case (b: DebugStep.Break): b
                            .distinct

                        for b in breakpoints: debugger.configureBreakpoint(b.className, b.line)
                        debuggee.launch()
                        playDebugSteps(debugger, debugSteps #[ , verbose = true ]#)
                except Throwable as _ex_ :
                    match _ex_ :
                    case DebugStepException(message, location): Failure(s"Debug step failed: {location}\n" + message)
                    case (e: Exception): Failure(s"Debug test failed due to unexpected error: {e.getMessage}")
                    case _: raise

            reportDebuggeeStatus(testSource, status)
        end verifyDebug

        private def playDebugSteps(debugger: Debugger, steps: Seq[DebugStepAssert[?]], verbose: Boolean = False): Unit =
            var thread: Option[ThreadReference] := `None`
            """ The DebugTests can only debug one thread at a time. It cannot handle breakpoints in concurrent threads.
                When thread is None, it means the JVM is running and no thread is waiting to be resumed.
                If thread is Some, it is waiting to be resumed by calling continue, step or next.
                While the thread is paused, it can be used for evaluation.
            """

            def location = thread.get.frame(0).location

            def continueIfPaused(): Unit =
                thread.foreach(debugger.`continue`)
                thread := `None`

            for case step in steps:
                from .DebugStep import *
                try:
                    match step:
                    case DebugStepAssert(Break(className, line), assertion):
                        continueIfPaused()
                        thread := Some(debugger.`break`())
                        if verbose: println(s"break {location} {location.method.name}")
                        assertion(location)
                    case DebugStepAssert(Next, assertion):
                        thread := Some(debugger.next(thread.get))
                        if verbose: println(s"next {location} {location.method.name}")
                        assertion(location)
                    case DebugStepAssert(Step, assertion):
                        thread := Some(debugger.step(thread.get))
                        if verbose: println(s"step {location} {location.method.name}")
                        assertion(location)
                    case DebugStepAssert(Eval(expr), assertion):
                        if verbose: println(s"eval {expr}")
                        result = debugger.evaluate(expr, thread.get)
                        if verbose: println(result.fold("error " + _, "result " + _))
                        assertion(result)
                except Throwable as _ex_ :
                    match _ex_ :
                    case (_: TimeoutException): raise new DebugStepException("Timeout", step.location)
                    case (e: DebugStepException): raise e
                    case NonFatal(e): raise new Exception(s"Debug step failed unexpectedly: {step.location}", e)
                    case _: raise
            # let the debuggee finish its execution
            continueIfPaused()
        end playDebugSteps

        private def reportDebuggeeStatus(testSource: TestSource, status: Status): Unit =
            match status:
            case Success(output): ()
            case Failure(output):
                if output == "": echo(s"Test '{testSource.title}' failed with no output")
                else:
                    echo(s"Test '{testSource.title}' failed with output:")
                    echo(output)
                failTestSource(testSource)
            case Timeout:
                echo("failed because test " + testSource.title + " timed out")
                failTestSource(testSource, TimeoutFailure(testSource.title))
    end DebugTest
