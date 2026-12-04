# package dotty.tools.debug
from .com.sun.jdi import Location
from .dotty.tools.io import JPath
from .dotty.tools.utils import readLines
from scala.annotation import tailrec

private[debug] case class DebugStepAssert[T](step: DebugStep[T], assertion: T => Unit)(using val location: CheckFileLocation)
"""A debug step and an associated assertion to validate the step.
   A sequence of DebugStepAssert is parsed from the check file in tests/debug
"""

private[debug] object DebugStepAssert:
    private val sym = "[a-zA-Z0-9$.]+"
    private val line = r"\d+"
    private val trailing = r" *(?://.*)?".r  # empty or comment
    private val `break` = s"break ({sym}) ({line}){trailing}".r
    private val step = s"step ({sym}|{line}){trailing}".r
    private val next = s"next ({sym}|{line}){trailing}".r
    private val multiLineEval = s"eval{trailing}".r
    private val eval = s"eval (.*)".r
    private val result = "result (.*)".r
    private val error = "error (.*)".r
    private val multiLineError = s"error{trailing}".r
    from .DebugStep import *

    def parseCheckFile(checkFile: JPath): Seq[DebugStepAssert[?]] =
        allLines = readLines(checkFile.toFile)

        @tailrec def loop(lines: List[String], acc: List[DebugStepAssert[?]]): List[DebugStepAssert[?]] =
            witness val location: CheckFileLocation =
                CheckFileLocation(checkFile, allLines.size - lines.size + 1)

            match lines:
            case Nil: acc.reverse
            case `break`(className: String, lineStr: String) :: tail:
                breakpointLine = lineStr.toInt

                step =
                    DebugStepAssert(Break(className, breakpointLine), checkClassAndLine(className, breakpointLine))

                loop(tail, step :: acc)
            case step(pattern: String) :: tail:
                step = DebugStepAssert(Step, checkLineOrMethod(pattern))
                loop(tail, step :: acc)
            case next(pattern: String) :: tail:
                step = DebugStepAssert(Next, checkLineOrMethod(pattern))
                loop(tail, step :: acc)
            case eval(expr: String) :: tail0:
                val (assertion, tail1) = parseEvalAssertion(tail0)
                step = DebugStepAssert(Eval(expr), assertion)
                loop(tail1, step :: acc)
            case multiLineEval() :: tail0:
                val (exprLines, tail1) = tail0.span(_.startsWith("  "))
                expr = exprLines.map(s => s.stripPrefix("  ")).mkString("\n")
                val (assertion, tail2) = parseEvalAssertion(tail1)
                step = DebugStepAssert(Eval(expr), assertion)
                loop(tail2, step :: acc)
            case trailing() :: tail: loop(tail, acc)
            case invalid :: tail: raise new Exception(s"Cannot parse debug step: {invalid} ({location})")

        def parseEvalAssertion(lines: List[String]): (Either[String, String] => Unit, List[String]) =
            witness val location: CheckFileLocation =
                CheckFileLocation(checkFile, allLines.size - lines.size + 1)

            match lines:
            case Nil: raise new Exception(s"Missing result or error")
            case trailing() :: tail: parseEvalAssertion(tail)
            case result(expected: String) :: tail: (checkResult(expected), tail)
            case error(expected: String) :: tail: (checkError(Seq(expected)), tail)
            case multiLineError() :: tail0:
                val (expected, tail1) = tail0.span(_.startsWith("  "))
                (checkError(expected.map(_.stripPrefix("  "))), tail1)
            case invalid :: _: raise new Exception(s"Cannot parse as result or error: {invalid} ({location})")

        loop(allLines, Nil)
    end parseCheckFile

    private def checkClassAndLine(className: String, breakpointLine: Int)(using CheckFileLocation)(location: Location): Unit =
        debugStepAssertEquals(location.declaringType.name, className)
        checkLine(breakpointLine)(location)

    private def checkLineOrMethod(pattern: String)(using CheckFileLocation): Location => Unit =
        pattern.toIntOption.map(checkLine).getOrElse(checkMethod(pattern))

    private def checkLine(expected: Int)(using CheckFileLocation)(location: Location): Unit =
        debugStepAssertEquals(location.lineNumber, expected)

    private def checkMethod(expected: String)(using CheckFileLocation)(location: Location): Unit =
        debugStepAssertEquals(location.method.name, expected)

    private def checkResult(expected: String)(using CheckFileLocation)(obtained: Either[String, String]): Unit =
        match obtained:
        case Left(obtained):
            debugStepFailed(s"|Evaluation failed:\n              |{obtained.replace("\n", "\n|")}".stripMargin)
        case Right(obtained): debugStepAssertEquals(obtained, expected)

    private def checkError(expected: Seq[String])(using CheckFileLocation)(obtained: Either[String, String]): Unit =
        match obtained:
        case Left(obtained):
            debugStepAssert(
                expected.forall(e => e.r.findFirstMatchIn(obtained).isDefined),
                s"|Expected:\n              |{expected.mkString("\n|")}\n              |Obtained:\n              |{obtained.replace("\n", "\n|")}".stripMargin
            )
        case Right(obtained):
            debugStepFailed:
                s"|Evaluation succeeded but failure expected.\n              |Obtained: {obtained}\n              |".stripMargin

    private def debugStepAssertEquals[T](obtained: T, expected: T)(using CheckFileLocation): Unit =
        debugStepAssert(obtained == expected, s"Obtained {obtained}, Expected: {expected}")

    private def debugStepAssert(assertion: Boolean, message: String)(using CheckFileLocation): Unit =
        if not assertion: debugStepFailed(message)

    private def debugStepFailed(message: String)(using location: CheckFileLocation): Unit =
        raise DebugStepException(message, location)
end DebugStepAssert
