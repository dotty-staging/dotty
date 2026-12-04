# package dotty
# package tools
# package vulpix
from .utils import TestPlatform, ToolArgs, ToolName, platformAndToolArgsFor, toolArgsFor
from java.io import File as JFile, PrintStream
from java.nio.file.StandardCopyOption import REPLACE_EXISTING
from java.nio.file import Files, NoSuchFileException, Paths
from java.nio.charset import Charset, StandardCharsets
from java.util import HashMap, Timer, TimerTask
from java.util.concurrent import ExecutionException, TimeUnit, TimeoutException, Executors as JExecutors
from scala.collection import mutable
from .mutable import ArrayBuffer
from .mutable import ListBuffer
from scala.io import Codec, Source
from scala.jdk.CollectionConverters import *
from scala.util import Random, Try, Using
from scala.util.Properties import isJavaAtLeast, javaSpecVersion
from scala.util.control import NonFatal
from .dotc import Compiler, Driver
from .dotty.tools.dotc import CoverageSupport
from .dotc.core.Contexts import *
from .dotc import report
from .dotc.interfaces.Diagnostic import ERROR, WARNING
from .dotc.reporting import Reporter, TestReporter
from .dotc.reporting import Diagnostic
from .dotc.util import SourceFile, SourcePosition, Spans, NoSourcePosition
from .io import AbstractFile, Directory, PlainDirectory

trait ParallelTesting extends RunnerOrchestration, CoverageSupport:
    """ A parallel testing suite whose goal is to integrate nicely with JUnit

        This trait can be mixed in to offer parallel testing to compile runs. When
        using this, you should be running your JUnit tests **sequentially**, as the
        test suite itself runs with a high level of concurrency.
    """
    from .ParallelTesting import *
    from .Status import Failure, Success, Timeout
    #[protected]# def testPlatform: TestPlatform = TestPlatform.JVM

    sealed trait TestSource:
        """ A test source whose files or directory of files is to be compiled
            in a specific way defined by the `Test`.
        """
        private val _self_ : {self} = self
        def name: String
        def outDir: JFile
        def flags: TestFlags
        def sourceFiles: Array[JFile]
        def checkFileBasePathCandidates: Array[String]
        def group: TestGroup

        def checkFile: Option[JFile] =
            checkFileBasePathCandidates.iterator.flatMap(base => Iterator(new JFile(s"{base}.{testPlatform}.check"), new JFile(s"{base}.check"))).find:
                _.exists()

        def runClassPath: String = outDir.getPath + JFile.pathSeparator + flags.runClassPath

        def title: String =
            match _self_ :
            case (_self_ : JointCompilationSource):
                if (_self_.files.length > 1): name else: _self_.files.head.getPath
            case (_self_ : SeparateCompilationSource): _self_.dir.getPath

        def withFlags(newFlags0: *String) =
            """ Adds the flags specified in `newFlags0` if they do not already exist"""
            newFlags = newFlags0.toArray
            if (not flags.options.containsSlice(newFlags)):
                match _self_ :
                case (_self_ : JointCompilationSource):
                    _self_.copy(flags = flags.`and`(*newFlags))(using _self_.group)
                case (_self_ : SeparateCompilationSource):
                    _self_.copy(flags = flags.`and`(*newFlags))(using _self_.group)
            else: _self_

        def withoutFlags(flags1: *String): TestSource =
            match _self_ :
            case (_self_ : JointCompilationSource):
                _self_.copy(flags = flags.without(*flags1))(using _self_.group)
            case (_self_ : SeparateCompilationSource):
                _self_.copy(flags = flags.without(*flags1))(using _self_.group)

        lazy val allToolArgs: ToolArgs =
            toolArgsFor(sourceFiles.toList.map(_.toPath), getCharsetFromEncodingOpt(flags))

        def buildInstructions(errors: Int, warnings: Int): String =
            """ Generate the instructions to redo the test from the command line"""
            sb = new StringBuilder
            maxLen = 80
            var lineLen := 0
            delimiter = " "
            sb.append:
                s"|\n            |Test '{title}' compiled with {errors} error(s) and {warnings} warning(s),\n            |the test can be reproduced by running from SBT (prefix it with ./bin/ if you\n            |want to run from the command line):".stripMargin
            sb.append("\n\nscalac ")
            flags.all.foreach: arg =>
                if (lineLen > maxLen):
                    sb.append(delimiter)
                    lineLen := 4
                sb.append(arg)
                lineLen += arg.length
                sb += c' '
            match _self_ :
            case (source: JointCompilationSource):
                source.sourceFiles.map(_.getPath).foreach: path =>
                    sb.append(delimiter)
                    sb += c"'"
                    sb.append(path)
                    sb += c"'"
                    sb += c' '
                sb.toString + "\n\n"
            case (_self_ : SeparateCompilationSource):  # TODO: this won't work when using other versions of compiler
                command = sb.toString
                fsb = new StringBuilder(command)
                _self_.compilationGroups.foreach: (_, files) =>
                    files.map(_.getPath).foreach: path =>
                        fsb.append(delimiter)
                        lineLen := 8
                        fsb += c"'"
                        fsb.append(path)
                        fsb += c"'"
                        fsb += c' '
                    fsb.append("\n\n")
                    fsb.append(command)
                fsb.toString + "\n\n"

        override def toString: String =
            match sourceFiles:
            case Array(f): f.getPath
            case _: outDir.getPath.stripPrefix(defaultOutputDirName).stripPrefix(name).stripPrefix("/")

    private enum FromTastyCompilationMode:
        case NotFromTasty, FromTasty, FromBestEffortTasty
        case WithBestEffortTasty(bestEffortDir: JFile)

    from .FromTastyCompilationMode import *

    private case class JointCompilationSource(name: String, files: Array[JFile], flags: TestFlags, outDir: JFile, fromTasty: FromTastyCompilationMode = NotFromTasty, decompilation: Boolean = False)(using val group: TestGroup) extends TestSource:
        """ A group of files that may all be compiled together, with the same flags
            and output directory
        """
        def sourceFiles: Array[JFile] = files.filter(isSourceFile)

        def checkFileBasePathCandidates: Array[String] =
            sourceFiles.map(f => f.getPath.replaceFirst("\\.(scala|java|mc)$", ""))

    case class SeparateCompilationSource(name: String, dir: JFile, flags: TestFlags, outDir: JFile)(using val group: TestGroup) extends TestSource:
        """ A test source whose files will be compiled separately according to their
            suffix `_X`
        """
        from .SeparateCompilationSource import *
        case class Group(ordinal: Int, compiler: String)

        lazy val compilationGroups: List[(Group, Array[JFile])] =
            def groupFor(file: JFile): Group =
                groupSuffix =
                    file.getName.dropWhile(_ != c'_').stripSuffix(".scala").stripSuffix(".java").stripSuffix(".mc")

                groupSuffixParts = groupSuffix.split("_")

                ordinal =
                    groupSuffixParts.collectFirst:
                        case GroupOrdinal(n): n.nn.toInt
                    .getOrElse(Int.MinValue)

                compiler =
                    groupSuffixParts.collectFirst:
                        case CompilerVersion(c): c.nn
                    .getOrElse("")

                Group(ordinal, compiler)

            dir.listFiles.filter(isSourceFile).groupBy(groupFor).toList.sortBy((g, _) => (g.ordinal, g.compiler)).map: (g, f) =>
                (g, f.sorted)

        def sourceFiles = compilationGroups.map(_._2).flatten.toArray
        def checkFileBasePathCandidates: Array[String] = Array(dir.getPath)

    object SeparateCompilationSource:
        val CompilerVersion = "c([\\d\\.]+)".r
        val HasCompilerVersion = "_c([\\d\\.]+)".r.unanchored
        val GroupOrdinal = "(\\d+)".r

    #[protected]# def shouldSkipTestSource(testSource: TestSource): Boolean =
        """ Skip if there are no sources, such as in a spurious directory,
            or when compiling with a legacy compiler which may not run under this jdk.
        """
        files = testSource.sourceFiles
        files.length == 0 or not TestConfiguration.usingBaselineJava and testSource.matchWith:
            case (separate: SeparateCompilationSource): separate.compilationGroups.exists((group, _) => group.compiler.nonEmpty)
            case _: files.exists(f => SeparateCompilationSource.HasCompilerVersion.matches(f.getName))

    #[protected]# def shouldReRun(testSource: TestSource): Boolean =
        TestReporter.lastRunFailedTests.forall: rerun =>
            match testSource:
            case JointCompilationSource(_, files, _, _, _, _):
                rerun.exists(filter => files.exists(file => file.getPath.contains(filter)))
            case SeparateCompilationSource(_, dir, _, _): rerun.exists(dir.getPath.contains)

    #[protected]# trait CompilationLogic:
        val self: Test
        def suppressErrors = False

        private def compileTestSource(testSource: TestSource): Try[List[TestReporter]] =
            """Compiles the test source.
               @return The reporters containing the results of all the compilation runs for this test source.
            """
            Try:
                match testSource:
                case JointCompilationSource(name, files, flags, outDir, fromTasty, decompilation) as testSource:
                    reporter =
                        match fromTasty:
                        case NotFromTasty:
                            if testSource.sourceFiles.length == 1:
                                match testSource.sourceFiles(0).getName:
                                case SeparateCompilationSource.HasCompilerVersion(version):
                                    compiler = version.nn.stripSuffix(".")
                                    compileWithOtherCompiler(compiler, testSource.sourceFiles, flags, outDir)
                                case _: compile(testSource.sourceFiles, flags, outDir)
                            else: compile(testSource.sourceFiles, flags, outDir)
                        case FromTasty: compileFromTasty(flags, outDir)
                        case FromBestEffortTasty: compileFromBestEffortTasty(flags, outDir)
                        case WithBestEffortTasty(bestEffortDir):
                            compileWithBestEffortTasty(testSource.sourceFiles, bestEffortDir, flags, outDir)

                    List(reporter)
                case SeparateCompilationSource(_, dir, flags, outDir) as testSource:
                    testSource.compilationGroups.map: (group, files) =>
                        if group.compiler.isEmpty: compile(files, flags, outDir)
                        else: compileWithOtherCompiler(group.compiler, files, flags, outDir)

        def countErrorsAndWarnings(reporters: Seq[TestReporter]): (Int, Int) =
            reporters.foldLeft((0, 0)):
                case ((err, warn), r): (err + r.errorCount, warn + r.warningCount)

        def countErrors(reporters: Seq[TestReporter]) = countErrorsAndWarnings(reporters)._1
        def countWarnings(reporters: Seq[TestReporter]) = countErrorsAndWarnings(reporters)._2
        def reporterFailed(r: TestReporter) = r.errorCount > 0

        def diffTest(testSource: TestSource, checkFile: JFile, actual: List[String], reporters: Seq[TestReporter], logger: LoggedRunnable) =
            """Checks if the given actual lines are the same as the ones in the check file.
               If not, fails the test.
            """
            for msg in FileDiff.check(testSource.title, actual, checkFile.getPath):
                if (Properties.testsUpdateCheckfile):
                    FileDiff.dump(checkFile.toPath.toString, actual)
                    echo("Updated checkfile: " + checkFile.getPath)
                else:
                    onFailure(testSource, reporters, logger, Some(msg))
                    outFile = checkFile.toPath.resolveSibling(s"{checkFile.toPath.getFileName}.out").toString
                    FileDiff.dump(outFile, actual)
                    echo(FileDiff.diffMessage(checkFile.getPath, outFile))

        def encapsulatedCompilation(testSource: TestSource) =
            """ Entry point: runs the test"""
            new LoggedRunnable:
                private val _self_ : {self} = self

                def checkTestSource(): Unit =
                    tryCompile(testSource):
                        reportersOrCrash = compileTestSource(testSource)
                        onComplete(testSource, reportersOrCrash, _self_)
                        registerCompletion()
                        # Pool threads are reused, so a leftover interrupt would fail an unrelated test later,
                        # e.g. with a `ClosedByInterruptException` when reading its sources.
                        if Thread.interrupted():
                            realStderr.println:
                                s"Warning: {Thread.currentThread.getName} was left interrupted after compiling {testSource.title}; clearing the interrupt"

        private def onComplete(testSource: TestSource, reportersOrCrash: Try[Seq[TestReporter]], logger: LoggedRunnable): Unit =
            """ This callback is executed once the compilation of this test source finished"""
            try:
                match reportersOrCrash:
                case util.Failure(exn):
                    onFailure(
                        testSource,
                        Nil,
                        logger,
                        Some(s"Fatal compiler crash when compiling: {testSource.title}:\n{exn.getMessage}{exn.getStackTrace.map("\n\tat " + _).mkString}")
                    )
                case util.Success(reporters) if not reporters.exists(_.skipped):
                    match maybeFailureMessage(testSource, reporters):
                    case Some(msg): onFailure(testSource, reporters, logger, Option(msg).filter(_.nonEmpty))
                    case `None`: onSuccess(testSource, reporters, logger)
                case _: ()
            except Throwable as _ex_ :
                match _ex_ :
                case NonFatal(ex):
                    echo(s"Exception thrown onComplete (probably by a reporter) in {testSource}: {ex.getClass}")
                    Try(ex.printStackTrace()).recover: _ =>
                        trace = ex.getStackTrace.map(_.toString)  # compute this first in case getStackTrace throws an exception
                        echo:
                            s"{ex.getClass.getName} message could not be printed due to an exception while computing the message."
                        if trace.nonEmpty: trace.foreach(echo) else: echo(s"{ex.getClass.getName} stack trace is empty.")
                    .getOrElse:
                        echo:
                            s"{ex.getClass.getName} stack trace could not be printed due to an exception while printing the stack trace."
                    failTestSource(testSource)
                case _: raise

        def maybeFailureMessage(testSource: TestSource, reporters: Seq[TestReporter]): Option[String] =
            """Based on the reporters obtained after the compilation, determines if this test has failed.
               If it has, returns a Some with an error message. Otherwise, returns None.
               As the conditions of failure are different for different test types, this method should be
               overridden by the concrete implementations of this trait.
            """
            if (reporters.exists(reporterFailed)): Some(s"Compilation failed for: '{testSource.title}'")
            else: `None`

        open def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable): Unit =
            ()
        """ Callback on successful compilation. May be overridden for further checks that may fail the test."""

        def onFailure(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable, message: Option[String]): Unit =
            """If the test failed to compile or the compiler crashed, this callback will be called."""
            message.foreach(echo)
            reporters.filter(reporterFailed).foreach(logger.logReporterContents)
            logBuildInstructions(testSource, reporters)
            failTestSource(testSource)
    end CompilationLogic

    #[protected]# open class Test(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using summaryReport: SummaryReporting) extends CompilationLogic:
        """ Each `Test` takes the `testSources` and performs the compilation and assertions
            according to the implementing class "neg", "run" or "pos".
        """
        private val test: {self} = self
        from .summaryReport import addFailedTest, addReproduceInstruction, addSkippedTest, reportFailed, reportPassed
        #[protected]# val realStdout: PrintStream = System.out
        #[protected]# val realStderr: PrintStream = System.err

        trait LoggedRunnable extends Runnable:
            """ A runnable that logs its contents in a buffer"""
            def checkTestSource(): Unit
            """ Instances of `LoggedRunnable` implement this method instead of the
                `run` method
            """

            private val logBuffer = ArrayBuffer.empty[String]
            def log(msg: String): Unit = logBuffer.append(msg)
            def logReporterContents(reporter: TestReporter): Unit = reporter.messages.foreach(log)

            def echo(msg: String): Unit =
                log(msg)
                test.echo(msg)

            def run(): Unit =
                checkTestSource()
                summaryReport.echoToLog(logBuffer)

        private val filteredSources =
            """ All testSources left after filtering out"""
            filteredByName =
                if (Properties.testsFilter.isEmpty): testSources
                else:
                    testSources.filter:
                        case JointCompilationSource(_, files, _, _, _, _):
                            Properties.testsFilter.exists(filter => files.exists(file => file.getPath.contains(filter)))
                        case SeparateCompilationSource(_, dir, _, _): Properties.testsFilter.exists(dir.getPath.contains)

            filteredByName.filterNot(shouldSkipTestSource(_)).filter(shouldReRun(_))

        val sourceCount = filteredSources.length
        """ Total amount of test sources being compiled by this test"""

        private var _testSourcesCompleted := 0
        private def testSourcesCompleted: Int = _testSourcesCompleted

        #[protected]# def registerCompletion() =
            """ Complete the current compilation with the amount of errors encountered"""
            synchronized(_testSourcesCompleted += 1)

        sealed trait Failure
        case class JavaCompilationFailure(reason: String) extends Failure
        case class TimeoutFailure(title: String) extends Failure
        case object Generic extends Failure
        private var _failures := Set.empty[Failure]
        private var _failureCount := 0

        #[protected]# def fail(failure: Failure = Generic): Unit =
            """ Fail the current test"""
            synchronized:
                _failures := _failures + failure
                _failureCount := _failureCount + 1

        def didFail: Boolean = _failureCount != 0

        def failureReasons: Set[Failure] = _failures
        """ A set of the different failures"""

        def failureCount: Int = _failureCount
        """ Number of failed tests"""

        private var _skipCount := 0
        #[protected]# def registerSkip(): Unit = synchronized(_skipCount += 1)
        def skipCount: Int = _skipCount

        #[protected]# def logBuildInstructions(testSource: TestSource, reporters: Seq[TestReporter]) =
            val (errCount, warnCount) = countErrorsAndWarnings(reporters)
            errorMsg = testSource.buildInstructions(errCount, warnCount)
            addFailureInstruction(errorMsg)

        private val reproduceInstructions = ArrayBuffer.empty[String]
        """ Instructions on how to reproduce failed test source compilations"""

        #[protected]# def addFailureInstruction(ins: String): Unit =
            synchronized(reproduceInstructions.append(ins))

        private val failedTestSources = ArrayBuffer.empty[FailedTestInfo]
        """ The test sources that failed according to the implementing subclass"""

        #[protected]# def failTestSource(testSource: TestSource, reason: Failure = Generic) =
            synchronized:
                extra =
                    match reason:
                    case TimeoutFailure(title): s", test '{title}' timed out"
                    case JavaCompilationFailure(msg): s", java test sources failed to compile with: \n{msg}"
                    case Generic: ""

                failedTestSources.append(FailedTestInfo(testSource.title, s" failed" + extra))
                fail(reason)

        #[protected]# def echo(msg: String): Unit =
            """ Prints to `System.err` if we're not suppressing all output"""
            if (not suppressAllOutput):
                # pad right so that output is at least as large as progress bar line
                paddingRight = " " * math.max(0, 80 - msg.length)
                realStderr.println(msg + paddingRight)

        private def updateProgressMonitor(start: Long): Unit =
            """ Print a progress bar for the current `Test`"""
            if testSourcesCompleted < sourceCount and not isUserDebugging:
                realStdout.print(s"\r{makeProgressBar(start)}")

        private def finishProgressMonitor(start: Long): Unit =
            realStdout.println(s"\r{makeProgressBar(start)}")

        private def makeProgressBar(start: Long): String =
            tCompiled = testSourcesCompleted
            timestamp = (System.currentTimeMillis - start) / 1000
            progress = (tCompiled.toDouble / sourceCount * 40).toInt
            past = "=" * math.max(progress - 1, 0)
            curr = if progress > 0: ">" else: ""
            next = " " * (40 - progress)
            s"[{past}{curr}{next}] completed ({tCompiled}/{sourceCount}, {failureCount} failed, {timestamp}s)"

        #[protected]# def tryCompile(testSource: TestSource)(op: => Unit): Unit =
            """ Wrapper function to make sure that the compiler itself did not crash -
                if it did, the test should automatically fail.
            """
            try: op
            except Throwable as _ex_ :
                match _ex_ :
                case NonFatal(e):
                    # if an exception is thrown during compilation, the complete test
                    # run should fail
                    failTestSource(testSource)
                    e.printStackTrace()
                    registerCompletion()
                    raise e
                case _: raise

        #[protected]# open def compile(files0: Array[JFile], flags0: TestFlags, targetDir: JFile): TestReporter =
            def flattenFiles(f: JFile): Array[JFile] =
                if (f.isDirectory): f.listFiles.flatMap(flattenFiles) else: Array(f)

            val files: Array[JFile] = files0.flatMap(flattenFiles)
            val (platformFiles, toolArgs) =
                platformAndToolArgsFor(files.toList.map(_.toPath), getCharsetFromEncodingOpt(flags0))
            spec = r"(\d+)(\+)?".r

            testIsFiltered =
                match toolArgs.get(ToolName.Test):
                case Some("-jvm" :: spec(n, more) :: Nil):
                    if more == "+": isJavaAtLeast(n.nn) else: javaSpecVersion == n
                case Some(args): raise new IllegalStateException(args.mkString("unknown test option: ", ", ", ""))
                case `None`: True

            def scalacOptions = toolArgs.getOrElse(ToolName.Scalac, Nil)
            def javacOptions = toolArgs.getOrElse(ToolName.Javac, Nil)
            # Allow tests to override -d, e.g., for testing in the Playground
            flags1 = if flags0.options.contains("-d"): flags0 else: flags0.`and`("-d", targetDir.getPath)
            var flags := flags1.`and`(*scalacOptions).withClasspath(targetDir.getPath)
            # We must set -sourceroot for SemanticDB extraction to work properly inside an IDE,
            # but we have many existing coverage tests that assume it is not set, so as a workaround:
            if not flags.all.contains("-coverage-out"):
                flags := flags.`and`("-sourceroot", TestSources.rootPath().toAbsolutePath.toString)

            def compileWithJavac(fs: Array[String]) =
                if (fs.nonEmpty):
                    fullArgs = Array("-encoding", StandardCharsets.UTF_8.name) ++ flags.javacFlags ++ javacOptions ++ fs
                    process = Runtime.getRuntime.exec("javac" +: fullArgs)
                    output = Source.fromInputStream(process.getErrorStream).mkString
                    if process.waitFor() != 0: Some(output) else: `None`
                else: `None`

            reporter = mkReporter

            driver =
                if (times == 1): new Driver
                else:
                    new Driver:
                        private def ntimes(n: Int)(op: Int => Reporter): Reporter =
                            (1 `to` n).foldLeft(emptyReporter)((_, i) => op(i))

                        override def doCompile(comp: Compiler, files: List[AbstractFile])(using Context) =
                            ntimes(times): run =>
                                start = System.nanoTime()
                                rep = super.doCompile(comp, files)
                                report.echoToLog(List(s"\ntime run {run}: {(System.nanoTime - start) / 1000000}ms"))
                                rep

            allArgs = flags.all
            if testIsFiltered:
                # If a test contains a Java file that cannot be parsed by Dotty's Java source parser, its
                # name must contain the string "JAVA_ONLY".
                dottyFiles = files.filterNot(_.getName.contains("JAVA_ONLY")).map(_.getPath)

                dottyFiles0 =
                    if platformFiles.isEmpty: dottyFiles
                    else:
                        excludedFiles =
                            platformFiles.collect:
                                case (plat, files) if plat != testPlatform: files
                            .flatten.toSet

                        dottyFiles.filterNot(excludedFiles)

                driver.process(allArgs ++ dottyFiles0, reporter = reporter)

                # todo a better mechanism than ONLY. test: -scala-only?
                javaFiles =
                    files.filter(_.getName.endsWith(".java")).filterNot(_.getName.contains("SCALA_ONLY")).map(_.getPath)

                javaErrors = compileWithJavac(javaFiles)
                if (javaErrors.isDefined):
                    echo(s"\njava compilation failed: \n{javaErrors.get}")
                    fail(failure = JavaCompilationFailure(javaErrors.get))
            else:
                registerSkip()
                reporter.setSkip()
            reporter

        private def parseErrors(errorsText: String, compilerVersion: String, pageWidth: Int) =
            errorPattern = "^.*Error: (.*\\.scala):(\\d+):(\\d+).*".r
            brokenClassPattern = "^class file (.*) is broken.*".r
            warnPattern = "^.*Warning: (.*\\.scala):(\\d+):(\\d+).*".r
            summaryPattern = "\\d+ (?:warning|error)s? found".r
            indent = "    "
            var diagnostics := List.empty[Diagnostic.Error]

            def barLine(start: Boolean) =
                s"{indent}{if start: "╭" else: "╰"}{"┄" * pageWidth}{if start: "╮" else: "╯"}\n"

            def errorLine(line: String) = s"{indent}┆{String.format(s"%-{pageWidth}s", stripAnsi(line))}┆\n"
            def stripAnsi(str: String): String = str.replaceAll("\u001b\\[\\d+m", "")

            def addToLast(str: String): Unit =
                match diagnostics:
                case head :: tail: diagnostics := Diagnostic.Error(s"{head.msg.message}{str}", head.pos) :: tail
                case Nil: ()

            var inError := False
            for line in errorsText.linesIterator:
                match line:
                case warnPattern(filePath, line, column) as error: inError := False
                case errorPattern(filePath, line, column) as error:
                    inError := True
                    lineNum = line.nn.toInt
                    columnNum = column.nn.toInt
                    abstractFile = AbstractFile.getFile(filePath.nn).nn
                    sourceFile = SourceFile(abstractFile, new PlainDirectory(Directory(".")), Codec.UTF8)
                    offset = sourceFile.lineToOffset(lineNum - 1) + columnNum - 1
                    span = Spans.Span(offset)
                    sourcePos = SourcePosition(sourceFile, span)
                    addToLast(barLine(start = False))
                    diagnostics ::= Diagnostic.Error(
                        s"Compilation of {filePath} with Scala {compilerVersion} failed at line: {line}, column: {column}.\nFull error output:\n{barLine(start = True)}{errorLine(error)}",
                        sourcePos
                    )
                case brokenClassPattern(filePath) as error:
                    inError := True
                    diagnostics ::= Diagnostic.Error(
                        s"{error}\nFull error output:\n{barLine(start = True)}{errorLine(error)}",
                        NoSourcePosition
                    )
                case summaryPattern(): ()  # Ignored
                case line if inError: addToLast(errorLine(line))
                case _: ()
            addToLast(barLine(start = False))
            diagnostics.reverse

        private def stripCoverageOptions(flags: TestFlags): TestFlags =
            """ Older compilers don't support `-coverage-out` or `-Ycheck:instrumentCoverage`."""
            def loop(opts: List[String]): List[String] =
                match opts:
                case "-coverage-out" :: _ :: tail: loop(tail)
                case flag :: tail if flag.startsWith("-Ycheck:") and flag.contains("instrumentCoverage"): loop(tail)
                case other :: tail: other :: loop(tail)
                case Nil: Nil

            flags.copy(options = loop(flags.options.toList).toArray)

        #[protected]# def compileWithOtherCompiler(compiler: String, files: Array[JFile], flags: TestFlags, targetDir: JFile): TestReporter =
            def artifactClasspath(organizationName: String, moduleName: String) =
                from .coursier import *

                dep =
                    Dependency(
                        Module(Organization(organizationName), ModuleName(moduleName), attributes = Map.empty),
                        VersionConstraint(compiler)
                    )

                Fetch().addDependencies(dep).run().mkString(JFile.pathSeparator)

            pageWidth = TestConfiguration.pageWidth - 20
            fileArgs = files.map(_.getPath)

            def scala2Command(): Array[String] =
                assert(
                    not flags.options.contains("-scalajs"),
                    "Compilation tests with Scala.js on Scala 2 are not supported.\nThis test can be skipped using the `// scalajs: --skip` tag"
                )
                stdlibClasspath = artifactClasspath("org.scala-lang", "scala-library")
                scalacClasspath = artifactClasspath("org.scala-lang", "scala-compiler")

                flagsArgs =
                    flags.copy(options = Array.empty, defaultClassPath = stdlibClasspath).withClasspath(targetDir.getPath).`and`("-d", targetDir.getPath).all

                scalacCommand = Array("java", "-cp", scalacClasspath, "scala.tools.nsc.Main")
                scalacCommand ++ flagsArgs ++ fileArgs

            def scala3Command(): Array[String] =
                stdlibClasspath = artifactClasspath("org.scala-lang", "scala3-library_3")
                scalacClasspath = artifactClasspath("org.scala-lang", "scala3-compiler_3")

                flagsArgs =
                    stripCoverageOptions(flags).copy(defaultClassPath = stdlibClasspath).withClasspath(targetDir.getPath).`and`("-d", targetDir.getPath).`and`("-pagewidth", pageWidth.toString).all

                scalacCommand = Array("java", "-cp", scalacClasspath, "dotty.tools.dotc.Main")
                scalacCommand ++ flagsArgs ++ fileArgs

            command = if compiler.startsWith("2"): scala2Command() else: scala3Command()
            process = Runtime.getRuntime.exec(command)
            reporter = mkReporter
            errorsText = Source.fromInputStream(process.getErrorStream).mkString
            if process.waitFor() != 0:
                diagnostics = parseErrors(errorsText, compiler, pageWidth)
                diagnostics.foreach: diag =>
                    context = (new ContextBase).initialCtx
                    reporter.report(diag)(using context)
            reporter
        end compileWithOtherCompiler

        #[protected]# def compileFromBestEffortTasty(flags0: TestFlags, targetDir: JFile): TestReporter =
            classes = flattenFiles(targetDir).filter(isBestEffortTastyFile).map(_.toString)
            flags = flags0 `and` "-from-tasty" `and` "-Ywith-best-effort-tasty"
            reporter = mkReporter
            driver = new Driver
            driver.process(flags.all ++ classes, reporter = reporter)
            reporter

        #[protected]# def compileWithBestEffortTasty(files0: Array[JFile], bestEffortDir: JFile, flags0: TestFlags, targetDir: JFile): TestReporter =
            flags = flags0.`and`("-Ywith-best-effort-tasty").`and`("-d", targetDir.getPath)
            reporter = mkReporter
            driver = new Driver

            args =
                Array("-classpath", flags.defaultClassPath + JFile.pathSeparator + bestEffortDir.toString) ++ flags.options

            driver.process(args ++ files0.map(_.toString), reporter = reporter)
            reporter

        #[protected]# def compileFromTasty(flags0: TestFlags, targetDir: JFile): TestReporter =
            tastyOutput = new JFile(targetDir.getPath + "_from-tasty")
            tastyOutput.mkdir()
            flags = flags0.`and`("-d", tastyOutput.getPath) `and` "-from-tasty"
            classes = flattenFiles(targetDir).filter(isTastyFile).map(_.toString)
            reporter = mkReporter
            driver = new Driver
            driver.process(flags.all ++ classes, reporter = reporter)
            reporter

        private def mkLogLevel = if suppressErrors or suppressAllOutput: ERROR + 1 else: ERROR
        private def mkReporter = TestReporter.reporter(realStdout, logLevel = mkLogLevel)

        #[protected]# def diffCheckfile(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable) =
            testSource.checkFile.foreach:
                diffTest(testSource, _, reporterOutputLines(reporters), reporters, logger)

        private def reporterOutputLines(reporters: Seq[TestReporter]): List[String] =
            reporters.flatMap(_.consoleOutput.linesIterator).toList

        private[ParallelTesting] def executeTestSuite(): {self} =
            assert(testSourcesCompleted == 0, "not allowed to re-use a `CompileRun`")
            if filteredSources.nonEmpty:
                pool =
                    JExecutors.newWorkStealingPool(threadLimit.getOrElse(Runtime.getRuntime.availableProcessors()))

                timer = new Timer
                logProgress = not Properties.isRunByCI and sourceCount > 1 and not suppressAllOutput
                start = System.currentTimeMillis()
                if logProgress:
                    realStdout.println:
                        s"Testing {Console.BOLD}{Console.BLUE}{filteredSources.head.name}{Console.RESET}"
                    timer.schedule((() => updateProgressMonitor(start)): TimerTask, 100 #[ms]#, 200 #[ms]#)
                eventualResults = [pool.submit(encapsulatedCompilation(target)) for target in filteredSources]
                # Only shut the pool down once all tasks are done: on JDK 19-21, a shut-down `ForkJoinPool`
                # may interrupt workers whose task is blocked in `managedBlock` (e.g. waiting for javac in
                # `Process.waitFor`), see https://bugs.openjdk.org/browse/JDK-8336883
                deadline = System.nanoTime() + TimeUnit.MINUTES.toNanos(20)

                allDone =
                    eventualResults.forall: fut =>
                        try:
                            fut.get(deadline - System.nanoTime(), TimeUnit.NANOSECONDS)
                            True
                        except TimeoutException: False
                        except ExecutionException: True
                # reported below

                pool.shutdown()
                if not allDone:
                    remaining = ListBuffer.empty[TestSource]
                    for (src, res) in filteredSources.lazyZip(eventualResults): if not res.isDone: remaining += src
                    pool.shutdownNow()
                    System.setOut(realStdout)
                    System.setErr(realStderr)
                    raise:
                        new TimeoutException(s"Compiling targets timed out, remaining targets: {remaining.mkString(", ")}")
                for fut in eventualResults:
                    try: fut.get()
                    except Exception as ex:
                        System.err.println(ex.getMessage)
                        ex.printStackTrace()
                if logProgress:
                    timer.cancel()
                    finishProgressMonitor(start)
                if didFail:
                    reportFailed()
                    failedTestSources.toSet.foreach(addFailedTest)
                    reproduceInstructions.foreach(addReproduceInstruction)
                else: reportPassed()
            else:
                groupInfo = testSources.map(_.group).distinct.mkString(",")
                if Properties.testsFilter.isEmpty:
                    reportFailed()
                    addFailedTest(FailedTestInfo(groupInfo, "No tests available under target - erroneous test?"))
                else:
                    addSkippedTest:
                        FailedTestInfo(groupInfo, s"No files matched \"{Properties.testsFilter.mkString(",")}\" in test")
            self

        private def flattenFiles(f: JFile): Array[JFile] =
            """ Returns all files in directory or the file if not a directory"""
            if (f.isDirectory): f.listFiles.flatMap(flattenFiles) else: Array(f)

        open def description =
            match self.getClass.getSimpleName.stripSuffix("Test"):
            case "": "Test"
            case name: name
    end Test

    private class PosTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput)

    #[protected]# open class WarnTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput):
        override def suppressErrors = True

        override open def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable): Unit =
            diffCheckfile(testSource, reporters, logger)

        override def maybeFailureMessage(testSource: TestSource, reporters: Seq[TestReporter]): Option[String] =
            lazy val (expected, expCount) = getWarnMapAndExpectedCount(testSource.sourceFiles.toIndexedSeq)
            lazy val diagnostics = reporters.flatMap(_.diagnostics.toSeq.sortBy(_.pos.line))
            lazy val (unfulfilled, unexpected) = getMissingExpectedWarnings(expected, diagnostics.iterator)
            lazy val obtCount = expCount - unfulfilled.length + unexpected.length
            lazy val messages = diagnostics.map(d => s" at {d.pos.line + 1}: {d.message}")

            def showLines(title: String, lines: Seq[String]) =
                if lines.isEmpty: "" else: lines.mkString(s"{title}\n", "\n", "")

            def hasMissingAnnotations = unfulfilled.nonEmpty or unexpected.nonEmpty
            def showDiagnostics = showLines("-> following the diagnostics:", messages)
            Option:
                if reporters.exists(_.errorCount > 0):
                    s"Compilation failed for: {testSource.title}\n             |{showDiagnostics}\n             |".stripMargin.trim.linesIterator.mkString(
                        "\n",
                        "\n",
                        ""
                    )
                else if expCount != obtCount:
                    s"|Wrong number of warnings encountered when compiling {testSource}\n              |expected: {expCount}, actual: {obtCount}\n              |{showLines("Unfulfilled expectations:", unfulfilled)}\n              |{showLines("Unexpected warnings:", unexpected)}\n              |{showDiagnostics}\n              |".stripMargin.trim.linesIterator.mkString(
                        "\n",
                        "\n",
                        ""
                    )
                else if hasMissingAnnotations:
                    s"|Warnings found on incorrect row numbers when compiling {testSource}\n              |{showLines("Unfulfilled expectations:", unfulfilled)}\n              |{showLines("Unexpected warnings:", unexpected)}\n              |{showDiagnostics}\n              |".stripMargin.trim.linesIterator.mkString(
                        "\n",
                        "\n",
                        ""
                    )
                else if not expected.isEmpty:
                    s"\nExpected warnings(s) have {{<warning position>=<unreported warning>}}: {expected}"
                else: None
        end maybeFailureMessage

        def getWarnMapAndExpectedCount(files: Seq[JFile]): (HashMap[String, Integer], Int) =
            map = HashMap[String, Integer]()
            var count := 0

            def bump(key: String): Unit =
                match map.get(key):
                case None: map.put(key, 1)
                case n: map.put(key, n + 1)
                count += 1

            for file in files:
                if isSourceFile(file):
                    comment = r"{commentStart(file)}(?: *)(nopos-)?warn".r
                    Using.resource(Source.fromFile(file, StandardCharsets.UTF_8.name)): source =>
                        source.getLines().zipWithIndex.foreach: (line, lineNbr) =>
                            comment.findAllMatchIn(line).foreach:
                                case comment("nopos-"): bump("nopos")
                                case _: bump(s"{file.getPath}:{lineNbr + 1}")
            (map, count)

        # return unfulfilled expected warnings and unexpected diagnostics
        def getMissingExpectedWarnings(expected: HashMap[String, Integer], reporterWarnings: Iterator[Diagnostic]): (List[String], List[String]) =
            unexpected = ListBuffer.empty[String]

            def relativize(path: String): String =
                path.split(JFile.separatorChar).dropWhile(_ != "tests").mkString(JFile.separator)

            def seenAt(key: String): Boolean =
                match expected.get(key):
                case None: False
                case 1:
                    expected.remove(key)
                    True
                case n:
                    expected.put(key, n - 1)
                    True

            def sawDiagnostic(d: Diagnostic): Unit =
                srcpos = d.pos.nonInlined
                if srcpos.exists:
                    key = s"{relativize(srcpos.source.path)}:{srcpos.line + 1}"
                    if not seenAt(key): unexpected += key
                else if not seenAt("nopos"): unexpected += relativize(srcpos.source.path)

            reporterWarnings.foreach(sawDiagnostic)
            splitter = r"(?:[^:]*):(\d+)".r

            unfulfilled =
                expected.asScala.keys.toList.sortBy:
                    case splitter(n): n.nn.toInt
                    case _: -1

            (unfulfilled, unexpected.toList)
        end getMissingExpectedWarnings
    end WarnTest

    # Like a WarnTest but without // warning;
    # these tests were originally written outside of this infrastructure and lack such annotations.
    #[protected]# open class PatmatTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput):
        override def suppressErrors = True

        override open def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable): Unit =
            diffCheckfile(testSource, reporters, logger)

    #[protected]# open class RewriteTest(testSources: List[TestSource], checkFiles: Map[JFile, JFile], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput):
        private def verifyOutput(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable) =
            testSource.sourceFiles.foreach: file =>
                if checkFiles.contains(file):
                    checkFile = checkFiles(file)

                    actual =
                        source = Source.fromFile(file, StandardCharsets.UTF_8.name)
                        try: source.getLines().toList
                        finally: source.close()

                    diffTest(testSource, checkFile, actual, reporters, logger)
            # check that the rewritten code compiles
            new CompilationTest(testSource).checkCompile()

        override open def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable) =
            verifyOutput(testSource, reporters, logger)

    #[protected]# open class RunTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using summaryReport: SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput):
        private def verifyOutput(checkFile: Option[JFile], dir: JFile, testSource: TestSource, warnings: Int, reporters: Seq[TestReporter], logger: LoggedRunnable) =
            from .testSource import allToolArgs, runClassPath, title
            match runMain(runClassPath, allToolArgs):
            case Success(output):
                for file in checkFile:
                    if file.exists: diffTest(testSource, file, output.linesIterator.toList, reporters, logger)
            case Failure(""):
                echo(s"Test '{title}' failed with no output")
                failTestSource(testSource)
            case Failure(output):
                echo(s"Test '{title}' failed with output:")
                echo(output)
                failTestSource(testSource)
            case Timeout:
                echo(s"failed because test '{title}' timed out")
                failTestSource(testSource, TimeoutFailure(title))

        override open def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable) =
            verifyOutput(
                testSource.checkFile,
                testSource.outDir,
                testSource,
                countWarnings(reporters),
                reporters,
                logger
            )

    private class NegTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput):
        override def suppressErrors = True

        override def maybeFailureMessage(testSource: TestSource, reporters: Seq[TestReporter]): Option[String] =
            lazy val (errorMap, expectedErrors) =
                getErrorMapAndExpectedCount(testSource.sourceFiles.toIndexedSeq)
            lazy val actualErrors = reporters.foldLeft(0)(_ + _.errorCount)
            lazy val (expected, unexpected) =
                getMissingExpectedErrors(errorMap, reporters.iterator.flatMap(_.errors))
            def hasMissingAnnotations = expected.nonEmpty or unexpected.nonEmpty

            def showLines(title: String, lines: Seq[String]) =
                if lines.isEmpty: "" else: lines.mkString(s"{title}\n", "\n", "")

            def showErrors =
                "-> following the errors:\n" + reporters.flatMap(_.allErrors.sortBy(_.pos.line).map(e => s"{e.pos.line + 1}: {e.message}")).mkString(" at ", "\n at ", "")

            Option:
                if actualErrors == 0: s"\nNo errors found when compiling neg test {testSource}"
                else if expectedErrors == 0:
                    s"|No expected errors marked in {testSource} -- use // error or // nopos-error\n              |actual error count: {actualErrors}\n              |{unexpected.mkString("Unexpected errors:\n", "\n", "")}\n              |{showErrors}\n              |".stripMargin.trim.linesIterator.mkString(
                        "\n",
                        "\n",
                        ""
                    )
                else if expectedErrors != actualErrors:
                    s"|Wrong number of errors encountered when compiling {testSource}\n              |expected: {expectedErrors}, actual: {actualErrors}\n              |{expected.mkString("Unfulfilled expectations:\n", "\n", "")}\n              |{unexpected.mkString("Unexpected errors:\n", "\n", "")}\n              |{showErrors}\n              |".stripMargin.trim.linesIterator.mkString(
                        "\n",
                        "\n",
                        ""
                    )
                else if hasMissingAnnotations:
                    s"|Errors found on incorrect row numbers when compiling {testSource}\n              |{showLines("Unfulfilled expectations:", expected)}\n              |{showLines("Unexpected errors:", unexpected)}\n              |{showErrors}\n              |".stripMargin.trim.linesIterator.mkString(
                        "\n",
                        "\n",
                        ""
                    )
                else if not errorMap.isEmpty:
                    s"\nExpected error(s) have {{<error position>=<unreported error>}}: {errorMap}"
                else: None
        end maybeFailureMessage

        override def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable): Unit =
            diffCheckfile(testSource, reporters, logger)

        # In neg-tests we allow two or three types of error annotations.
        # Normally, `// error` must be annotated on the correct line number.
        # `// nopos-error` allows for an error reported without a position.
        # `// anypos-error` allows for an error reported with a position that can't be annotated in the check file.
        #
        # We collect these in a map `"file:row" -> numberOfErrors`, for
        # nopos and anypos errors we save them in `"file" -> numberOfNoPosErrors`
        def getErrorMapAndExpectedCount(files: Seq[JFile]): (HashMap[String, Integer], Int) =
            errorMap = new HashMap[String, Integer]
            var expectedErrors := 0

            def bump(key: String): Unit =
                match errorMap.get(key):
                case None: errorMap.put(key, 1)
                case n: errorMap.put(key, n + 1)
                expectedErrors += 1

            for file in files:
                if isSourceFile(file):
                    start = commentStart(file)
                    comment = r"{start}( *)(nopos-|anypos-)?error".r
                    Using.resource(Source.fromFile(file, StandardCharsets.UTF_8.name)): source =>
                        source.getLines().zipWithIndex.foreach: (line, lineNbr) =>
                            comment.findAllMatchIn(line).foreach: m =>
                                match m.group(2):
                                case prefix if m.group(1).nn.isEmpty:
                                    what = Option(prefix).getOrElse("")
                                    echo:
                                        s"Warning: {file.getCanonicalPath}:{lineNbr}: found `{start}{what}error` but expected `{start} {what}error`, skipping comment"
                                case "nopos-": bump("nopos")
                                case "anypos-": bump("anypos")
                                case _: bump(s"{file.getPath}:{lineNbr + 1}")
            (errorMap, expectedErrors)
        end getErrorMapAndExpectedCount

        # return unfulfilled expected errors and unexpected diagnostics.
        # the errorMap of expected errors is drained and returned as unfulfilled.
        # a diagnostic at EOF after NL is recorded at the preceding line,
        # to obviate `anypos-error` in that case.
        def getMissingExpectedErrors(errorMap: HashMap[String, Integer], reporterErrors: Iterator[Diagnostic]): (List[String], List[String]) =
            unexpected = ListBuffer.empty[String]
            unpositioned = ListBuffer.empty[String]

            def seenAt(key: String): Boolean =
                match errorMap.get(key):
                case None: False
                case 1:
                    errorMap.remove(key)
                    True
                case n:
                    errorMap.put(key, n - 1)
                    True

            def sawDiagnostic(d: Diagnostic): Unit =
                srcpos = d.pos.nonInlined.adjustedAtEOF
                path = srcpos.source.path
                if srcpos.exists:
                    key = s"{path}:{srcpos.line + 1}"
                    if not seenAt(key): unexpected += key
                else if not seenAt("nopos"): unpositioned += path

            reporterErrors.foreach(sawDiagnostic)
            if errorMap.get("anypos") == unexpected.size:
                errorMap.remove("anypos")
                unexpected.clear()
            (errorMap.asScala.keys.toList, (unexpected ++ unpositioned).toList)
        end getMissingExpectedErrors

    private class NoCrashTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput):
        override def suppressErrors = True

        override def maybeFailureMessage(testSource: TestSource, reporters: Seq[TestReporter]): Option[String] =
            `None`

    private class NoBestEffortErrorsTest(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput):
        override def suppressErrors = True

        override def maybeFailureMessage(testSource: TestSource, reporters: Seq[TestReporter]): Option[String] =
            unsucceffulBestEffortErrorMsg = "Unsuccessful best-effort compilation."

            val failedBestEffortCompilation: Seq[TestReporter] =
                reporters.collect:
                    case testReporter if testReporter.errors.exists(_.msg.message.startsWith(unsucceffulBestEffortErrorMsg)):
                        testReporter

            if not failedBestEffortCompilation.isEmpty:
                Some(failedBestEffortCompilation.flatMap(_.consoleOutput.linesIterator).mkString("\n"))
            else: `None`

    class CompilationTest #[private]# (val targets: List[TestSource], val times: Int, val shouldDelete: Boolean, val threadLimit: Option[Int], val shouldFail: Boolean, val shouldSuppressOutput: Boolean):
        """ The `CompilationTest` is the main interface to `ParallelTesting`, it
            can be instantiated via one of the following methods:

            - `compileFile`
            - `compileDir`
            - `compileList`
            - `compileFilesInDir`
            - `compileShallowFilesInDir`

            Each compilation test can then be turned into either a "pos", "neg" or
            "run" test:

            ```
            compileFile("tests/pos/i1103.scala", opts).pos()
            ```

            These tests can be customized before calling one of the execution
            methods, for instance:

            ```
            compileFile("tests/pos/i1103.scala", opts).times(2).verbose.pos()
            ```

            Which would compile `i1103.scala` twice with the verbose flag as a "pos"
            test.

            pos tests
            =========
            Pos tests verify that the compiler is able to compile the given
            `TestSource`s and that they generate no errors or exceptions during
            compilation

            neg tests
            =========
            Neg tests are expected to generate a certain amount of errors - but not
            crash the compiler. In each `.scala` file, you specify the line on which
            the error will be generated, e.g:

            ```
            val x: String = 1 // error
            ```

            if a line generates multiple errors, you need to annotate it multiple
            times. For a line that generates two errors:

            ```
            val y: String = { val y1: String = 1; 2 } // error // error
            ```

            Certain errors have no position, if you need to check these annotate the
            file anywhere with `// nopos-error`

            run tests
            =========
            Run tests are a superset of pos tests, they both verify compilation and
            that the compiler does not crash. In addition, run tests verify that the
            tests are able to run as expected.

            Run tests need to have the following form:

            ```
            object Test {
              def main(args: Array[String]): Unit = ()
            }
            ```

            This is because the runner instantiates the `Test` class and calls the
            main method.

            Other definitions are allowed in the same file, but the file needs to at
            least have the `Test` object with a `main` method.

            To verify output you may use `.check` files. These files should share the
            name of the file or directory that they are testing. For instance:

            ```none
            .
            └── tests
                ├── i1513.scala
                └── i1513.check
            ```

            If you are testing a directory under separate compilation, you would
            have:

            ```none
            .
            └── tests
                ├── myTestDir
                │   ├── T_1.scala
                │   ├── T_2.scala
                │   └── T_3.scala
                └── myTestDir.check
            ```

            In the above example, `i1513.scala` and one of the files `T_X.scala`
            would contain a `Test` object with a main method.

            Composing tests
            ===============
            Since this is a parallel test suite, it is essential to be able to
            compose tests to take advantage of the concurrency. This is done using
            `aggregateTests` in the companion, which will ensure that aggregation is allowed.
        """
        from .org.junit.Assert import fail

        {{<def this(target: TestSource) =
          this(List(target), 1, true, None, false, false)>}}

        {{<def this(targets: List[TestSource]) =
          this(targets, 1, true, None, false, false)>}}

        def copy(targets: List[TestSource], times: Int = times, shouldDelete: Boolean = shouldDelete, threadLimit: Option[Int] = threadLimit, shouldFail: Boolean = shouldFail, shouldSuppressOutput: Boolean = shouldSuppressOutput): CompilationTest =
            CompilationTest(targets, times, shouldDelete, threadLimit, shouldFail, shouldSuppressOutput)

        def name: String = targets.headOption.map(_.name).getOrElse("???")

        def checkCompile()(using SummaryReporting): {self} =
            """ Creates a "pos" test run, which makes sure that all tests pass
                compilation without generating errors and that they do not crash the
                compiler
            """
            checkPass(new PosTest(targets, times, threadLimit, shouldFail or shouldSuppressOutput))

        def checkWarnings()(using SummaryReporting): {self} =
            checkPass(new WarnTest(targets, times, threadLimit, shouldFail or shouldSuppressOutput))

        def checkPatmat()(using SummaryReporting): {self} =
            checkPass(new PatmatTest(targets, times, threadLimit, shouldFail or shouldSuppressOutput))

        def checkNoBestEffortError()(using SummaryReporting): {self} =
            """ Creates a "neg" test run, which makes sure that each test manages successful
                best-effort compilation, without any errors related to pickling/unpickling
                of betasty files.
            """
            test = new NoBestEffortErrorsTest(targets, times, threadLimit, shouldFail).executeTestSuite()
            cleanup()
            if (test.didFail):
                fail:
                    "Best-effort test should not have shown a \"Unsuccessful best-effort compilation\" error, but did"
            self

        def checkExpectedErrors()(using SummaryReporting): {self} =
            """ Creates a "neg" test run, which makes sure that each test generates the
                correct number of errors at the correct positions. It also makes sure
                that none of these tests crashes the compiler.
            """
            test = new NegTest(targets, times, threadLimit, shouldSuppressOutput).executeTestSuite()
            cleanup()
            if shouldFail and not test.didFail and test.skipCount == 0:
                fail(s"Neg test shouldn't have failed, but did. Reasons:\n{reasonsForFailure(test)}")
            else if not shouldFail and test.didFail: fail("Neg test should have failed, but did not")
            self
        end checkExpectedErrors

        def checkNoCrash()(using SummaryReporting): {self} =
            """ Creates a "fuzzy" test run, which makes sure that each test compiles (or not) without crashing"""
            checkFail(new NoCrashTest(targets, times, threadLimit, shouldSuppressOutput), "Fuzzy")

        def checkRuns()(using SummaryReporting): {self} =
            """ Creates a "run" test run, which is a superset of "pos". In addition to
                making sure that all tests pass compilation and that they do not crash
                the compiler; it also makes sure that all tests can run with the
                expected output
            """
            checkPass(new RunTest(targets, times, threadLimit, shouldFail or shouldSuppressOutput))

        def checkRewrites()(using SummaryReporting): {self} =
            """ Tests `-rewrite`, which makes sure that the rewritten files still compile
                and agree with the expected result (if specified).

                Check files are only supported for joint compilation sources.
            """
            # use the original check file, to simplify update of check files
            var checkFileMap := Map.empty[JFile, JFile]

            # copy source file to targets, as they will be changed
            copiedTargets =
                targets.map:
                    case JointCompilationSource(_, files, _, outDir, _, _) as target:
                        files2 =
                            files.map: f =>
                                dest = copyToDir(outDir, f)
                                checkFile = new JFile(f.getPath.replaceFirst("\\.scala$", ".check"))
                                if (checkFile.exists): checkFileMap := checkFileMap.updated(dest, checkFile)
                                dest

                        target.copy(files = files2)(using target.group)
                    case SeparateCompilationSource(_, dir, _, outDir) as target:
                        target.copy(dir = copyToDir(outDir, dir))(using target.group)

            test =
                if dotty.Properties.testsInstrumentCoverage:
                    new RewriteTestWithCoverage(
                        copiedTargets,
                        checkFileMap,
                        times,
                        threadLimit,
                        shouldFail or shouldSuppressOutput
                    )
                else:
                    new RewriteTest(copiedTargets, checkFileMap, times, threadLimit, shouldFail or shouldSuppressOutput)

            checkFail(test, "Rewrite")

        def checkPass(test: Test): {self} =
            test.executeTestSuite()
            cleanup()
            if not shouldFail and test.didFail:
                fail(s"{test.description} test failed, but should not, reasons:\n{reasonsForFailure(test)}")
            else if shouldFail and not test.didFail and test.skipCount == 0:
                fail(s"{test.description} test should have failed, but didn't")
            self

        private def checkFail(test: Test, desc: String): {self} =
            test.executeTestSuite()
            cleanup()
            if shouldFail and not test.didFail and test.skipCount == 0:
                fail(s"{desc} test shouldn't have failed, but did. Reasons:\n{reasonsForFailure(test)}")
            else if not shouldFail and test.didFail: fail(s"{desc} test failed")
            self

        private def cleanup(): {self} =
            """ Deletes output directories and files"""
            if shouldDelete: delete()
            self

        private def reasonsForFailure(test: Test): String =
            """ Extracts `Failure` set and renders from `Test`."""
            if test.failureCount == 0: ""
            else:
                test.failureReasons.collect:
                    case test.TimeoutFailure(title): s"  - test '{title}' timed out"
                    case test.JavaCompilationFailure(msg):
                        header = "  - java compilation failed with:\n"
                        msg.linesIterator.map("      " + _).mkString(header, "\n", "")
                    case test.Generic: "  - generic failure (see test output)"
                .mkString(s"encountered {test.failureCount} test failure(s):\n", "\n", "")

        private def copyToDir(dir: JFile, file: JFile): JFile =
            """ Copies `file` to `dir` - taking into account if `file` is a directory,
                and if so copying recursively
            """
            target = Paths.get(dir.getPath, file.getName)
            Files.copy(file.toPath, target, REPLACE_EXISTING)
            if (file.isDirectory): file.listFiles.map(copyToDir(target.toFile, _))
            target.toFile

        def times(i: Int): CompilationTest =
            """ Builds a `CompilationTest` which performs the compilation `i` times on
                each target
            """
            new CompilationTest(targets, i, shouldDelete, threadLimit, shouldFail, shouldSuppressOutput)

        def verbose: CompilationTest =
            """ Builds a `Compilationtest` which passes the verbose flag and logs the
                classpath
            """
            new CompilationTest(
                targets.map(t => t.withFlags("-verbose", "-Ylog-classpath")),
                times,
                shouldDelete,
                threadLimit,
                shouldFail,
                shouldSuppressOutput
            )

        def keepOutput: CompilationTest =
            """ Builds a `CompilationTest` which keeps the generated output files

                This is needed for tests like idempotency tests that rely on checking output files.
            """
            new CompilationTest(targets, times, False, threadLimit, shouldFail, shouldSuppressOutput)

        def limitThreads(i: Int): CompilationTest =
            """ Builds a `CompilationTest` with a limited level of concurrency with
                maximum `i` threads
            """
            new CompilationTest(targets, times, shouldDelete, Some(i), shouldFail, shouldSuppressOutput)

        def expectFailure: CompilationTest =
            """ Builds a `CompilationTest` where the executed test is expected to fail

                This behaviour is mainly needed for the tests that test the test suite.
            """
            new CompilationTest(
                targets,
                times,
                shouldDelete,
                threadLimit,
                shouldFail = True,
                shouldSuppressOutput
            )

        def suppressAllOutput: CompilationTest =
            """ Builds a `CompilationTest` where all output is suppressed

                This behaviour is mainly needed for the tests that test the test suite.
            """
            new CompilationTest(
                targets,
                times,
                shouldDelete,
                threadLimit,
                shouldFail,
                shouldSuppressOutput = True
            )

        def delete(): Unit = targets.foreach(t => delete(t.outDir))
        """ Delete all output files generated by this `CompilationTest`"""

        private def delete(file: JFile): Unit =
            if file.isDirectory: file.listFiles.foreach(delete)
            try: Files.delete(file.toPath)
            except NoSuchFileException: ()
            # already deleted, everything's fine

    object CompilationTest:
        def aggregateTests(tests: *CompilationTest): CompilationTest =
            """ Compose test targets from `tests`

                It does this, only if all the tests are mutually compatible.
                Otherwise it throws an `IllegalArgumentException`.

                Grouping tests together like this allows us to take advantage of the
                concurrency offered by this test suite, as each call to an executing
                method (`pos()` / `checkExpectedErrors()`/ `run()`) will spin up a thread pool with the
                maximum allowed level of concurrency. Doing this for only a few targets
                does not yield any real benefit over sequential compilation.

                As such, each `CompilationTest` should contain as many targets as
                possible.
            """
            assert(tests.nonEmpty)

            def aggregate(test1: CompilationTest, test2: CompilationTest) =
                require(
                    test1.name == test2.name,
                    s"can't combine tests that have different names ({test1.name} {test2.name})"
                )
                require(test1.times == test2.times, "can't combine tests that are meant to be benchmark compiled")
                require(
                    test1.shouldDelete == test2.shouldDelete,
                    "can't combine tests that differ on deleting output"
                )
                require(
                    test1.shouldFail == test2.shouldFail,
                    "can't combine tests that have different expectations on outcome"
                )
                require(
                    test1.shouldSuppressOutput == test2.shouldSuppressOutput,
                    "can't combine tests that both suppress and don't suppress output"
                )
                test1.copy(test1.targets ++ test2.targets)

            tests.reduce(aggregate)
    end CompilationTest

    def createOutputDirsForDir(d: JFile, sourceDir: JFile, outDir: JFile): JFile =
        """ Create out directory for directory `d`"""
        targetDir = new JFile(outDir, s"{sourceDir.getName}/{d.getName}")
        targetDir.mkdirs()
        targetDir

    private def createOutputDirsForFile(file: JFile, sourceDir: JFile, outDir: JFile): JFile =
        """ Create out directory for `file`"""
        uniqueSubdir = file.getName.substring(0, file.getName.lastIndexOf(c'.'))
        targetDir = new JFile(outDir, s"{sourceDir.getName}{JFile.separatorChar}{uniqueSubdir}")
        targetDir.mkdirs()
        targetDir

    private def checkRequirements(f: String, sourceDir: JFile, outDir: JFile): Unit =
        """ Make sure that directory string is as expected"""
        require(
            sourceDir.isDirectory and sourceDir.exists,
            "passed non-directory to `compileFilesInDir`: " + sourceDir
        )

    private def compilationTargets(sourceDir: JFile, fileFilter: FileFilter = FileFilter.NoFilter): (List[JFile], List[JFile]) =
        """ Separates directories from files and returns them as `(dirs, files)`"""
        sourceDir.listFiles.foldLeft((List.empty[JFile], List.empty[JFile])):
            case ((dirs, files), f):
                if (not fileFilter.accept(f.getName)): (dirs, files)
                else if (f.isDirectory): (f :: dirs, files)
                else if (isSourceFile(f)): (dirs, f :: files)
                else: (dirs, files)

    def compileFile(f: String, flags: TestFlags)(using testGroup: TestGroup): CompilationTest =
        """ Compiles a single file from the string path `f` using the supplied flags"""
        sourceFile = TestSources.getPath(f).toFile
        parent = sourceFile.getParentFile

        outDir =
            new JFile(
                new JFile(defaultOutputDir, testGroup.name),
                sourceFile.getName.substring(0, sourceFile.getName.lastIndexOf(c'.'))
            )

        require(
            sourceFile.exists and not sourceFile.isDirectory and (parent `ne` None) and parent.exists and parent.isDirectory,
            s"Source file: {f}, didn't exist"
        )

        target =
            JointCompilationSource(
                testGroup.name,
                Array(sourceFile),
                flags,
                createOutputDirsForFile(sourceFile, parent, outDir)
            )

        new CompilationTest(target)

    def compileDir(f: String, flags: TestFlags, randomOrder: Option[Int] = `None`, recursive: Boolean = True)(using testGroup: TestGroup): CompilationTest =
        """ Compiles a directory `f` using the supplied `flags`. This method does
            deep compilation, that is - it compiles all files and subdirectories
            contained within the directory `f`.

            By default, files are compiled in alphabetical order. An optional seed
            can be used for randomization.
        """
        outDir = new JFile(defaultOutputDir, testGroup.name)
        sourceDir = TestSources.getPath(f).toFile
        checkRequirements(f, sourceDir, outDir)

        def flatten(f: JFile): Array[JFile] =
            if (f.isDirectory):
                files = f.listFiles
                if (recursive): files.flatMap(flatten) else: files
            else: Array(f)

        # Sort files either alphabetically or randomly using the provided seed:
        sortedFiles = flatten(sourceDir).sorted

        randomized =
            match randomOrder:
            case `None`: sortedFiles
            case Some(seed): new Random(seed).shuffle(sortedFiles.toList).toArray

        # Directories in which to compile all containing files with `flags`:
        targetDir = new JFile(outDir, sourceDir.getName)
        targetDir.mkdirs()
        target = JointCompilationSource(testGroup.name, randomized, flags, targetDir)
        new CompilationTest(target)

    def compileList(testName: String, files: List[String], flags: TestFlags)(using testGroup: TestGroup): CompilationTest =
        """ Compiles all `files` together as a single compilation run. It is given a
            `testName` since files can be in separate directories and or be otherwise
            dissociated
        """
        # Directories in which to compile all containing files with `flags`:
        targetDir = new JFile(new JFile(defaultOutputDir, testGroup.name), testName)
        targetDir.mkdirs()
        assert(targetDir.exists, s"couldn't create target directory: {targetDir}")
        target = JointCompilationSource(testGroup.name, files.map(new JFile(_)).toArray, flags, targetDir)
        # Create a CompilationTest and let the user decide whether to execute a pos or a neg test
        new CompilationTest(target)

    def compileFilesInDir(f: String, flags: TestFlags, fileFilter: FileFilter = FileFilter.NoFilter)(using testGroup: TestGroup): CompilationTest =
        """ This function compiles the files and folders contained within directory
            `f` in a specific way.

            - Each file is compiled separately as a single compilation run
            - Each directory is compiled as a `SeparateCompilationTarget`, in this
              target all files are grouped according to the file suffix `_X` where `X`
              is a number. These groups are then ordered in ascending order based on
              the value of `X` and each group is compiled one after the other.
              A file can request compilation by a legacy compiler via a version suffix:
              `A_1_c3.2.0.scala` in group 1 is compiled by 3.2.0 when testing under the minimum supported JDK.

            For this function to work as expected, we use the same convention for
            directory layout as the old partest. That is:

            - Single files can have an associated check-file with the same name (but
              with file extension `.check`)
            - Directories can have an associated check-file, where the check file has
              the same name as the directory (with the file extension `.check`)
        """
        outDir = new JFile(defaultOutputDir, testGroup.name)
        sourceDir = TestSources.getPath(f).toFile
        checkRequirements(f, sourceDir, outDir)
        val (dirs, files) = compilationTargets(sourceDir, fileFilter)
        isPicklerTest = flags.options.contains("-Ytest-pickler")

        def picklerDirFilter(source: SeparateCompilationSource): Boolean =
            # Pickler tests stop after pickler not producing class/tasty files. The second part of the compilation
            # will not be able to compile due to the missing artifacts from the first part.
            not isPicklerTest or source.compilationGroups.length == 1

        targets =
            files.map: f =>
                out = createOutputDirsForFile(f, sourceDir, outDir)
                JointCompilationSource(testGroup.name, Array(f), flags, out)
            ++ dirs.map: dir =>
                out = createOutputDirsForDir(dir, sourceDir, outDir)
                SeparateCompilationSource(testGroup.name, dir, flags, out)
            .filter(picklerDirFilter)

        # Create a CompilationTest and let the user decide whether to execute a pos or a neg test
        new CompilationTest(targets)

    def compileBestEffortTastyInDir(f: String, flags: TestFlags, picklingFilter: FileFilter, unpicklingFilter: FileFilter)(using testGroup: TestGroup): BestEffortOptionsTest =
        """ A two step compilation test for best effort compilation pickling and unpickling.

            First, erroring neg test files are compiled with the `-Ybest-effort` option.
            If successful, then the produced Best Effort TASTy is re-compiled with
            '-Ywith-best-effort-tasty' to test the TastyReader for Best Effort TASTy.
        """
        bestEffortFlag = "-Ybest-effort"
        semanticDbFlag = "-Xsemanticdb"
        assert(
            not flags.options.contains(bestEffortFlag),
            "Best effort compilation flag should not be added manually"
        )
        outDir = new JFile(defaultOutputDir, testGroup.name)
        sourceDir = TestSources.getPath(f).toFile
        checkRequirements(f, sourceDir, outDir)
        val (dirsStep1, filteredPicklingFiles) = compilationTargets(sourceDir, picklingFilter)
        val (dirsStep2, filteredUnpicklingFiles) = compilationTargets(sourceDir, unpicklingFilter)

        class BestEffortCompilation(name: String, file: JFile, flags: TestFlags, outputDir: JFile) extends JointCompilationSource(name, Array(file), flags.`and`(bestEffortFlag).`and`(semanticDbFlag), outputDir):
            override def buildInstructions(errors: Int, warnings: Int): String =
                s"|\n            |Test '{title}' compiled with a compiler crash,\n            |the test can be reproduced by running:\n            |\n            |  sbt \"scalac {bestEffortFlag} {semanticDbFlag} {file}\"\n            |\n            |These tests can be disabled by adding `{file.getName}` to `compiler{JFile.separator}test{JFile.separator}dotc{JFile.separator}neg-best-effort-pickling.excludelist`\n            |".stripMargin

        class CompilationFromBestEffortTasty(name: String, file: JFile, flags: TestFlags, bestEffortDir: JFile) extends JointCompilationSource(name, Array(file), flags, bestEffortDir, fromTasty = FromBestEffortTasty):
            override def buildInstructions(errors: Int, warnings: Int): String =
                def beTastyFiles(file: JFile): Array[JFile] =
                    file.listFiles.flatMap: innerFile =>
                        if (innerFile.isDirectory): beTastyFiles(innerFile)
                        else if (isBestEffortTastyFile(innerFile)): Array(innerFile)
                        else: Array.empty[JFile]

                beTastyFilesString = beTastyFiles(bestEffortDir).mkString(" ")
                s"|\n            |Test '{title}' compiled with a compiler crash,\n            |the test can be reproduced by running:\n            |\n            |  sbt \"scalac -Ybest-effort {file}\"\n            |  sbt \"scalac --from-tasty -Ywith-best-effort-tasty {beTastyFilesString}\"\n            |\n            |These tests can be disabled by adding `{file.getName}` to `compiler{JFile.separator}test{JFile.separator}dotc{JFile.separator}neg-best-effort-unpickling.excludelist`\n            |\n            |".stripMargin

        val (bestEffortTargets, targetAndBestEffortDirs) =
            filteredPicklingFiles.map: f =>
                outputDir = createOutputDirsForFile(f, sourceDir, outDir)
                bestEffortDir = new JFile(outputDir, s"META-INF{JFile.separator}best-effort")
                (BestEffortCompilation(testGroup.name, f, flags, outputDir), (f, bestEffortDir))
            .unzip
        val (_, bestEffortDirs) = targetAndBestEffortDirs.unzip
        fileToBestEffortDirMap = targetAndBestEffortDirs.toMap
        picklingSet = filteredPicklingFiles.toSet

        fromTastyTargets =
            filteredUnpicklingFiles.filter(picklingSet.contains(_)).map: f =>
                bestEffortDir = fileToBestEffortDirMap(f)
                new CompilationFromBestEffortTasty(testGroup.name, f, flags, bestEffortDir)

        new BestEffortOptionsTest(
            new CompilationTest(bestEffortTargets).keepOutput,
            new CompilationTest(fromTastyTargets).keepOutput,
            bestEffortDirs,
            shouldDelete = True
        )

    def compileBestEffortIntegration(f: String, flags: TestFlags)(using testGroup: TestGroup) =
        """ A two step integration test for best effort compilation.

            Directories found in the directory `f` represent separate tests and must contain
            the 'err' and 'main' directories. First the (erroring) contents of the 'err'
            directory are compiled with the `Ybest-effort` option.
            Then, are the contents of 'main' are compiled with the previous best effort directory
            on the classpath using the option `-Ywith-best-effort-tasty`.
        """
        bestEffortFlag = "-Ybest-effort"
        semanticDbFlag = "-Xsemanticdb"
        withBetastyFlag = "-Ywith-best-effort-tasty"
        sourceDir = new JFile(f)
        dirs = sourceDir.listFiles.toList
        assert(dirs.forall(_.isDirectory), s"All files in {f} have to be directories.")
        val (step1Targets, step2Targets, bestEffortDirs) =
            dirs.map: dir =>
                step1SourceDir = new JFile(dir, "err")
                step2SourceDir = new JFile(dir, "main")
                step1SourceFiles = step1SourceDir.listFiles
                step2SourceFiles = step2SourceDir.listFiles
                outDir = new JFile(new JFile(defaultOutputDir, testGroup.name), dir.getName)
                step1OutDir = createOutputDirsForDir(step1SourceDir, step1SourceDir, outDir)
                step2OutDir = createOutputDirsForDir(step2SourceDir, step2SourceDir, outDir)

                step1Compilation =
                    JointCompilationSource(
                        testGroup.name,
                        step1SourceFiles,
                        flags.`and`(bestEffortFlag).`and`(semanticDbFlag),
                        step1OutDir,
                        fromTasty = NotFromTasty
                    )

                bestEffortDir = new JFile(step1OutDir, s"META-INF{JFile.separator}best-effort")

                step2Compilation =
                    JointCompilationSource(
                        testGroup.name,
                        step2SourceFiles,
                        flags.`and`(bestEffortFlag).`and`(withBetastyFlag).`and`(semanticDbFlag),
                        step2OutDir,
                        fromTasty = WithBestEffortTasty(bestEffortDir)
                    )

                (step1Compilation, step2Compilation, bestEffortDir)
            .unzip3
        BestEffortOptionsTest(
            new CompilationTest(step1Targets).keepOutput,
            new CompilationTest(step2Targets).keepOutput,
            bestEffortDirs,
            shouldDelete = True
        )

    class BestEffortOptionsTest(step1: CompilationTest, step2: CompilationTest, bestEffortDirs: List[JFile], shouldDelete: Boolean)(using testGroup: TestGroup):
        def checkNoCrash()(using SummaryReporting): {self} =
            step1.checkNoBestEffortError()  # Compile all files to generate the class files with best effort tasty
            step2.checkNoBestEffortError()  # Compile with best effort tasty
            if (shouldDelete):
                CompilationTest.aggregateTests(step1, step2).delete()

                def delete(file: JFile): Unit =
                    if (file.isDirectory): file.listFiles.foreach(delete)
                    try: Files.delete(file.toPath)  # already deleted, everything's fine
                    except NoSuchFileException: ()

                bestEffortDirs.foreach(t => delete(t))
            self

        def noCrashWithCompilingDependencies()(using SummaryReporting): {self} =
            step1.checkNoBestEffortError()  # Compile all files to generate the class files with best effort tasty
            step2.checkNoBestEffortError()  # Compile with best effort tasty
            self

    def compileShallowFilesInDir(f: String, flags: TestFlags)(using testGroup: TestGroup): CompilationTest =
        """ This function behaves similar to `compileFilesInDir` but it ignores
            sub-directories and as such, does **not** perform separate compilation
            tests.
        """
        outDir = new JFile(defaultOutputDir, testGroup.name)
        sourceDir = new JFile(f)
        checkRequirements(f, sourceDir, outDir)
        val (_, files) = compilationTargets(sourceDir)

        targets =
            files.map: file =>
                JointCompilationSource(
                    testGroup.name,
                    Array(file),
                    flags,
                    createOutputDirsForFile(file, sourceDir, outDir)
                )

        # Create a CompilationTest and let the user decide whether to execute a pos or a neg test
        new CompilationTest(targets)

    private def getCharsetFromEncodingOpt(flags: TestFlags) =
        flags.options.sliding(2).collectFirst:
            case Array("-encoding", encoding): Charset.forName(encoding)
        .getOrElse(StandardCharsets.UTF_8)

object ParallelTesting:
    def defaultOutputDirName: String = "out" + JFile.separator
    def defaultOutputDir: JFile = TestSources.getPath(defaultOutputDirName).toFile

    def isSourceFile(f: JFile): Boolean =
        name = f.getName
        name.endsWith(".scala") or name.endsWith(".java") or name.endsWith(".mc")

    def commentStart(f: JFile): String =
        """ The start of a line comment in `f`: `#` for magic sources, `//` otherwise"""
        if f.getName.endsWith(".mc"): "#" else: "//"

    def isTastyFile(f: JFile): Boolean = f.getName.endsWith(".tasty")
    def isBestEffortTastyFile(f: JFile): Boolean = f.getName.endsWith(".betasty")

    extension (pos: SourcePosition):
        private def adjustedAtEOF: SourcePosition =
            if pos.span.isSynthetic and pos.span.isZeroExtent and pos.span.exists and pos.span.start == pos.source.length and pos.source(pos.span.start - 1) == c'\n':
                pos.withSpan(pos.span.shift(-1))
            else: pos
