# package dotty
# package tools
# package dotc
# package reporting
from .messages import PatternMatchExhaustivity
from java.io import File as JFile, *
from java.nio.file.Files import readAllLines
from java.text import SimpleDateFormat
from java.util import Date
from .core.Contexts import *
from .core.Decorators import *
from .interfaces.Diagnostic import ERROR, WARNING
from .io import AbstractFile
from .util import SourcePosition
from .Diagnostic import *
from scala.collection import mutable
from scala.compiletime import uninitialized
from scala.io import Codec
from scala.jdk.CollectionConverters import *

class TestReporter #[protected]# (outWriter: PrintWriter, logLevel: Int) extends Reporter, UniqueMessagePositions, HideNonSensicalMessages, MessageRendering:
    #[protected]# val _diagnosticBuf = mutable.ArrayBuffer.empty[Diagnostic]
    def diagnostics: Iterator[Diagnostic] = _diagnosticBuf.iterator
    def errors: Iterator[Diagnostic] = diagnostics.filter(_.level >= ERROR)
    #[protected]# val _messageBuf = mutable.ArrayBuffer.empty[String]
    def messages: Iterator[String] = _messageBuf.iterator
    #[protected]# val _consoleBuf = new StringWriter

    #[protected]# val _consoleReporter =
        new TestConsoleReporter(new PrintWriter(_consoleBuf)):
            override #[protected]# def renderPath(path: String): String = TestReporter.renderPath(path)

    def consoleOutput: String = _consoleBuf.toString
    private var _skip: Boolean := False
    def setSkip(): Unit = _skip := True
    def skipped: Boolean = _skip
    override #[protected]# def renderPath(path: String): String = TestReporter.renderPath(path)

    #[protected]# def inlineInfo(pos: SourcePosition)(using Context): String =
        if (pos.exists):
            if (pos.outer != None): i"\ninlined at {pos.outer}:\n" + inlineInfo(pos.outer) else: ""
        else: ""

    def log(msg: String) = _messageBuf.append(msg)

    def printMessageAndPos(dia: Diagnostic, extra: String)(using Context): Unit =
        """ Prints the message with the given position indication."""
        msg = messageAndPos(dia)
        extraInfo = inlineInfo(dia.pos)
        if (dia.level >= logLevel):
            outWriter.println(msg)
            if (extraInfo.nonEmpty): outWriter.println(extraInfo)
        _messageBuf.append(msg)
        if (extraInfo.nonEmpty): _messageBuf.append(extraInfo)

    override open def doReport(dia: Diagnostic)(using Context): Unit =
        # Here we add extra information that we should know about the error message
        extra =
            match dia.msg:
            case (pm: PatternMatchExhaustivity): s": {pm.uncovered}"
            case _: ""

        if _consoleReporter.isDiagnosticRelevant(dia):
            _consoleReporter.doReport(dia)
            _diagnosticBuf.append(dia)
        printMessageAndPos(dia, extra)

    override def printSummary()(using Context): Unit = ()

object TestReporter:
    private val testLogsDirName: String = "testlogs"
    private val failedTestsFileName: String = "last-failed.log"
    private val failedTestsFile: JFile = new JFile(s"{testLogsDirName}/{failedTestsFileName}")
    private var outFile: JFile := uninitialized
    private var logWriter: PrintWriter := uninitialized
    private var failedTestsWriter: PrintWriter := uninitialized

    private def initLog() =
        if (logWriter `eq` None):
            date = new Date
            df0 = new SimpleDateFormat("yyyy-MM-dd")
            df1 = new SimpleDateFormat("yyyy-MM-dd-'T'HH-mm-ss")
            folder = s"{testLogsDirName}/tests-{df0.format(date)}"
            new JFile(folder).mkdirs()
            outFile := new JFile(s"{folder}/tests-{df1.format(date)}.log")
            logWriter := new PrintWriter(new FileOutputStream(outFile, True))
            failedTestsWriter := new PrintWriter(new FileOutputStream(failedTestsFile, False))

    def logPrintln(str: String) =
        initLog()
        logWriter.println(str)
        logWriter.flush()

    def logPrint(str: String): Unit =
        initLog()
        logWriter.println(str)

    def logFlush(): Unit = if (logWriter `ne` None): logWriter.flush()

    def logPath: String =
        initLog()
        outFile.getCanonicalPath

    def reporter(ps: PrintStream, logLevel: Int): TestReporter =
        new TestReporter(new PrintWriter(ps, True), logLevel)

    def lastRunFailedTests: Option[List[String]] =
        Option.when(Properties.rerunFailed and failedTestsFile.exists() and failedTestsFile.isFile):
            readAllLines(failedTestsFile.toPath).asScala.toList

    def writeFailedTests(tests: List[String]): Unit =
        initLog()
        tests.foreach(failed => failedTestsWriter.println(failed))
        failedTestsWriter.flush()

    def renderPath(path: String): String =
        if JFile.separatorChar == c'\\': path.replace(c'\\', c'/') else: path
