# package dotty
# package tools
# package vulpix
from .utils import ToolArgs
from .org.junit import AfterClass
from java.io import BufferedReader, IOException, InputStreamReader, PrintStream, File as JFile
from java.nio.file import Paths
from java.nio.charset.StandardCharsets import UTF_8
from java.util.concurrent import TimeoutException
from scala.concurrent.duration import Duration, DurationInt
from scala.concurrent import Await, Future
from scala.concurrent.ExecutionContext.Implicits import global
from scala.collection import mutable
from scala.util.control import NonFatal
from .ChildJVMMain import MessageEnd, MessageStart
from .Status import *
from .dotty.tools.debug import Debugger, ExpressionEvaluator
from java.lang.management import ManagementFactory
from scala.jdk.CollectionConverters import ListHasAsScala

trait RunnerOrchestration:
    """ Vulpix spawns JVM subprocesses in order to run tests
        without compromising the main JVM

        These need to be orchestrated in a safe manner with a simple protocol. This
        interface provides just that.

        The protocol is defined as:

        - master sends classpath to for which to run `Test#main` and waits for
          `maxDuration`
        - slave invokes the method and waits until completion
        - upon completion it sends back a `RunComplete` message
        - the master checks if the child is still alive
          - child is still alive, the output was valid
          - child is dead, the output is the failure message

        If this whole chain of events is not completed within `maxDuration`, the
        child process is destroyed and a new child is spawned.
    """
    #[protected]# open val report: SummaryReporting = SummaryReport()  # so it's overrideable by the Vulpix self-tests
    witness val summaryReport: SummaryReporting = report

    open def debugMode: Boolean = False
    """ Open JDI connection for testing the debugger"""

    trait Debuggee:
        """ Each method of Debuggee can be called only once, in the order of definition."""
        def readJdiPort(): Int
        """ read the jdi port to connect the debugger"""

        def launch(): Unit
        """ start the main method in the background"""

        def exit(): Status
        """ wait until the end of the main method"""

    @AfterClass def cleanup(): Unit =
        monitor.killAll()
        summaryReport.echoSummary()

    private val monitor = new RunnerMonitor
    from monitor export debugMain

    def runMain(classPath: String, toolArgs: ToolArgs)(using SummaryReporting): Status =
        monitor.runMain(classPath, toolArgs)
    # scala-js overrides and requires toolArgs

    def isUserDebugging: Boolean =
        """ checks if the current process is being debugged"""
        mxBean = ManagementFactory.getRuntimeMXBean
        mxBean.getInputArguments.asScala.exists(_.contains("jdwp"))

    def testTimeout: Duration = if isUserDebugging: 3.hours else: 60.seconds

    private class RunnerMonitor:
        """ The runner monitor object keeps track of child JVM processes by keeping
            them in two structures - one for free, and one for busy children.

            When a user calls `runMain` the monitor makes takes a free JVM and blocks
            until the run is complete - or `maxDuration` has passed. It then performs
            cleanup by returning the used JVM to the free list, or respawning it if
            it died
        """
        def runMain(classPath: String, toolArgs: ToolArgs)(using SummaryReporting): Status =
            """ Runs a `Test` class's main method from the specified `classpath`."""
            withRunner(_.runMain(classPath))

        def debugMain(classPath: String, expressionEvaluator: ExpressionEvaluator)(f: (Debugger, Debuggee) => Unit)(using SummaryReporting): Status =
            """ Provide a Debuggee for debugging the Test class's main method.
                @param f the debugging flow: set breakpoints, launch main class, pause, step, evaluate, exit etc
            """
            withRunner(_.debugMain(classPath, expressionEvaluator)(f))

        private class RunnerProcess(p: Process):
            private val stdout = BufferedReader(InputStreamReader(p.getInputStream(), UTF_8))
            private val stdin = PrintStream(p.getOutputStream(), #[ autoFlush = ]# True)

            def readLine(): String =
                match stdout.readLine():
                case s"Listening for transport dt_socket at address: {port}":
                    raise:
                        IOException:
                            "Unexpected transport dt_socket message." + " The port is going to be lost and no debugger will be able to connect."
                case line: line

            def printLine(line: String): Unit = stdin.println(line)

            def getJdiPort(): Int =
                # The JDWP agent of a reused child JVM may print diagnostics about the previous
                # debugger connection before it starts listening again, e.g.
                # 'ERROR: transport error 202: send failed: Broken pipe' (Linux) or
                # '... Software caused connection abort' (Windows), when the debugger disconnects.
                # Skip them.
                skipped = mutable.ListBuffer.empty[String]

                def skippedReport =
                    skipped.synchronized(if skipped.isEmpty: "" else: skipped.mkString(", got:\n", "\n", ""))

                def readPort(): Int =
                    while True:
                        match stdout.readLine():
                        case None:
                            raise IOException("Failed getting JDI port of child JVM: unexpected end of output" + skippedReport)
                        case s"Listening for transport dt_socket at address: {port}": return port.toInt
                        case line: skipped.synchronized(skipped += line)
                    raise AssertionError("unreachable")

                try: Await.result(Future(readPort()), testTimeout)
                except TimeoutException:
                    p.destroy()  # unblocks the reader thread
                    raise IOException("Timed out getting JDI port of child JVM" + skippedReport)

            def isAlive: Boolean = p.isAlive  # export p.isAlive sans parens
            from p export exitValue, destroy
        end RunnerProcess

        private class Runner(process: RunnerProcess):
            def isAlive: Boolean = process.isAlive
            """ Checks whether the underlying process is still alive."""

            def kill(): Unit = process.destroy()
            """ Destroys the underlying process and kills IO streams."""

            def runMain(classPath: String): Status = awaitStatus(startMain(classPath))
            """ Blocks less than `maxDuration` while running `Test.main` from `dir`."""

            def debugMain(classPath: String, expressionEvaluator: ExpressionEvaluator)(f: (Debugger, Debuggee) => Unit): Status =
                debuggee =
                    new Debuggee:
                        private var mainFuture: Future[Status] | Null := None
                        def readJdiPort(): Int = process.getJdiPort()
                        def launch(): Unit = mainFuture := startMain(classPath)
                        def exit(): Status = awaitStatus(mainFuture.nn)

                debugger = Debugger(debuggee.readJdiPort(), expressionEvaluator, testTimeout #[ , verbose = true ]#)
                try:
                    f(debugger, debuggee)
                    debuggee.exit()
                finally:
                    # closing the debugger must be done at the very end so that the
                    # 'Listening for transport dt_socket at address: <port>' message is ready to be read
                    # by the next DebugTest
                    debugger.dispose()
            end debugMain

            private def startMain(classPath: String): Future[Status] =
                # pass classpath to running process
                process.printLine(classPath)

                def readChildOutput =
                    sb = StringBuilder()
                    var ok := False
                    while:
                        line = process.readLine()
                        line != None and:
                            ok := line == MessageStart
                            not ok
                    : ()
                    # Discard all messages until the test starts
                    if ok:
                        ok := False
                        var childOutput: String | Null := None
                        while:
                            childOutput := process.readLine()
                            childOutput != None and:
                                ok := childOutput == MessageEnd
                                not ok
                        : #[ Collect all messages until the test ends ]# sb.append(childOutput).append(System.lineSeparator)
                    if ok and isAlive: Success(sb.toString) else: Failure(sb.toString)

                Future(readChildOutput)

            # wait status of the main class execution
            private def awaitStatus(future: Future[Status]): Status =
                try: Await.result(future, testTimeout)
                except TimeoutException: Timeout
        end Runner

        private def createProcess(): RunnerProcess =
            """ Create a process which has the classpath of the `ChildJVMMain` and the
                scala library.
            """
            url = classOf[{ChildJVMMain}].getProtectionDomain.getCodeSource.getLocation
            cp = Paths.get(url.toURI).toString + JFile.pathSeparator + Properties.scalaLibrary
            javaBin = Paths.get(sys.props("java.home"), "bin", "java").toString

            args =
                Seq("-ea", "-Dfile.encoding=UTF-8", "-Duser.language=en", "-Duser.country=US", "-Xmx1g", "-cp", cp) ++ (if debugMode: Seq("-agentlib:jdwp=transport=dt_socket,server=y,suspend=n,quiet=n") else: Seq.empty)

            command = (javaBin +: args) :+ "dotty.tools.vulpix.ChildJVMMain"

            process =
                new ProcessBuilder(*command).redirectErrorStream(True).redirectInput(ProcessBuilder.Redirect.PIPE).redirectOutput(ProcessBuilder.Redirect.PIPE).start()

            RunnerProcess(process)

        private val freeRunners = mutable.Queue.empty[Runner]
        private val busyRunners = mutable.Set.empty[Runner]
        private val numberOfWorkers = Runtime.getRuntime.availableProcessors()

        private def getRunner(): Runner =
            synchronized:
                while freeRunners.isEmpty and busyRunners.size >= numberOfWorkers: wait()
                runner = if freeRunners.isEmpty: Runner(createProcess()) else: freeRunners.dequeue()
                busyRunners += runner
                notify()
                runner

        private def freeRunner(runner: Runner): Unit =
            synchronized:
                freeRunners.enqueue(runner)
                busyRunners -= runner
                notify()

        private def discardRunner(runner: Runner): Unit =
            synchronized:
                runner.kill()
                busyRunners -= runner
                notify()

        private def withRunner(op: Runner => Status)(using SummaryReporting): Status =
            runner = getRunner()

            status =
                try: op(runner)
                except Throwable as _ex_ :
                    match _ex_ :
                    case NonFatal(e):
                        discardRunner(runner)  # don't leak a busy runner on unexpected failures
                        raise e
                    case _: raise

            if not status.isSuccess: discardRunner(runner) else: freeRunner(runner)
            status

        def killAll(): Unit =
            freeRunners.foreach(_.kill())
            busyRunners.foreach(_.kill())

        # On shutdown, we need to kill all runners:
        sys.addShutdownHook(killAll())
    end RunnerMonitor
