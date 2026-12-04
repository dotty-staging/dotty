# package dotty.tools.vulpix
from scala.jdk.CollectionConverters import *
from scala.util.Properties import javaSpecVersion, versionNumberString
from java.io import File
from java.nio.file import Files, Paths

object FileDiff:
    def diffCommand(expectFile: String, actualFile: String): String =
        s"git diff --no-index -- {expectFile} {actualFile}"

    def diffMessage(expectFile: String, actualFile: String): String =
        s"Test output dumped in: {actualFile}\n          |  See diff of the checkfile (`--color=always` for colored diff)\n          |    > {FileDiff.diffCommand(expectFile, actualFile)}\n          |  Replace checkfile with current output\n          |    > mv {actualFile} {expectFile}\n      ".stripMargin

    #at scala.quoted.runtime.impl.QuotesImpl$reflect$ClassDef$.module(QuotesImpl.scala:257)
    private val frame = "\\s+at [^(]+\\([^:]+:(\\d+)\\)".r

    def check(sourceTitle: String, outputLines: Seq[String], checkFile: String, tolerateMissing: Boolean = True): Option[String] =
        path = Paths.get(checkFile)
        if Files.exists(path):
            var stacked := False
            expected = Files.readAllLines(path).asScala

            actuals =  # ignore Unsafe warnings due to lazy vals
                if javaSpecVersion == "25" and versionNumberString.startsWith("3.8."):
                    outputLines.filter(not _.startsWith("WARNING:"))
                else: outputLines

            matched =
                expected.corresponds(actuals): (expected, actual) =>
                    matches(actual, expected) and:
                        framed = expected.endsWith(")") and frame.matches(expected)
                        if framed: stacked := True
                        not framed

            if stacked: Some(s"Check file {checkFile} includes a stack trace, which is brittle!")
            else if matched: `None`
            else:
                # Do not use a """ literal here with .stripMargin since `outputLines` may begin with |
                Some:
                    s"Output from '{sourceTitle}' did not match check file. Actual output:\n{outputLines.mkString(System.lineSeparator())}\n"
        else:
            assert(tolerateMissing, "Missing check file: " + path.toString)
            `None`

    def matches(actual: String, expect: String): Boolean =
        actual1 = actual.stripLineEnd
        expect1 = expect.stripLineEnd
        def matchesWindowsPath = File.separatorChar == c'\\' and actual1.replace(c'\\', c'/') == expect1
        actual1 == expect1 or matchesWindowsPath  # handle path mismatch on windows

    def matches(actual: Seq[String], expect: Seq[String]): Boolean =
        actual.length == expect.length and actual.lazyZip(expect).forall(matches)

    def dump(path: String, content: Seq[String]): Unit =
        outFile = dotty.tools.io.File(path)
        outFile.writeAll(content.mkString("", System.lineSeparator(), System.lineSeparator()))

    def checkAndDumpOrUpdate(sourceTitle: String, actualLines: Seq[String], checkFilePath: String, tolerateMissingCheckFile: Boolean = True): Boolean =
        outFilePath = checkFilePath + ".out"
        match FileDiff.check(sourceTitle, actualLines, checkFilePath, tolerateMissingCheckFile):
        case Some(msg) if dotty.Properties.testsUpdateCheckfile:
            Files.deleteIfExists(Paths.get(outFilePath))
            if actualLines.isEmpty: Files.deleteIfExists(Paths.get(checkFilePath))
            else: FileDiff.dump(checkFilePath, actualLines)
            println("Updated checkfile: " + checkFilePath)
            True
        case Some(msg):
            FileDiff.dump(outFilePath, actualLines)
            println(msg)
            println(FileDiff.diffMessage(checkFilePath, outFilePath))
            False
        case _:
            Files.deleteIfExists(Paths.get(outFilePath))
            True
