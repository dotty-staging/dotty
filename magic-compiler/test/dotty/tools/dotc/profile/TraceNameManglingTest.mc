# package dotty.tools.dotc.profile
from .org.junit.Assert import *
from .org.junit import *
from scala.annotation import tailrec
from .dotty.tools import DottyTest
from .dotty.tools.dotc.util import SourceFile
from .dotty.tools.dotc.core.Contexts import FreshContext
from java.nio.file import Files
from java.util import Locale

class TraceNameManglingTest extends DottyTest:
    override #[protected]# open def initializeCtx(fc: FreshContext): Unit =
        super.initializeCtx(fc)
        tmpDir = Files.createTempDirectory("trace_name_mangling_test").nn
        fc.setSetting(fc.settings.YprofileEnabled, True)
        fc.setSetting(
            fc.settings.YprofileTrace,
            tmpDir.resolve("trace.json").nn.toAbsolutePath().toString()
        )
        fc.setSetting(
            fc.settings.YprofileDestination,
            tmpDir.resolve("profiler.out").nn.toAbsolutePath().toString()
        )

    @Test def escapeBackslashes(): Unit =
        isWindows = sys.props("os.name").nn.toLowerCase(Locale.ROOT).nn.contains("windows")
        # It is not possible to create a file with backslash in name on Windows
        filename = if isWindows: "test.scala" else: "\\.scala"
        # See comment aboce for Windows limitations
        checkTraceEvents("\n      |class /\\ :\n      |  var /\\ = ???\n      |object /\\{\n      |  def /\\ = ???\n      |}".stripMargin, filename = filename):
            Set(r"class /\\", r"object /\\", r"method /\\", r"variable /\\", r"setter /\\_=").map(TraceEvent("typecheck", _)) ++ Set(TraceEvent("file", if isWindows: filename else: "\\\\.scala"))

    @Test def escapeDoubleQuotes(): Unit =
        filename = "\"quoted\".scala"
        checkTraceEvents("\n      |class `\"QuotedClass\"`:\n      |  var `\"quotedVar\"` = ???\n      |object `\"QuotedObject\"` {\n      |  def `\"quotedMethod\"` = ???\n      |}".stripMargin, filename = filename):
            Set(r"""class \"QuotedClass\"""", r"""object \"QuotedObject\"""", r"""method \"quotedMethod\"""", r"""variable \"quotedVar\"""").map(TraceEvent("typecheck", _)) ++ Set(TraceEvent("file", "\\\"quoted\\\".scala"))

    @Test def escapeNonAscii(): Unit =
        filename = "unic😀de.scala"
        checkTraceEvents("\n      |class ΩUnicodeClass:\n      |  var `中文Var` = ???\n      |object ΩUnicodeObject {\n      |  def 中文Method = ???\n      |}".stripMargin, filename = filename):
            Set("class \\u03A9UnicodeClass", "object \\u03A9UnicodeObject", "method \\u4E2D\\u6587Method", "variable \\u4E2D\\u6587Var").map(TraceEvent("typecheck", _)) ++ Set(TraceEvent("file", "unic\\uD83D\\uDE00de.scala"))

    case class TraceEvent(category: String, name: String)

    private def compileWithTracer(code: String, filename: String, afterPhase: String = "typer")(checkEvents: Seq[TraceEvent] => Unit) =
        runCtx =
            locally:
                source = SourceFile.virtual(filename, code)
                c = compilerWithChecker(afterPhase)((_, _) => ())
                run = c.newRun
                run.compileSources(List(source))
                run.runContext

        assert(not runCtx.reporter.hasErrors, "compilation failed")
        outfile = ctx.settings.YprofileTrace.value
        checkEvents:
            scala.io.Source.fromFile(outfile).getLines().collect:
                case s"{_}\"cat\":\"{category}\",\"name\":{name},\"ph\":{_}": TraceEvent(category, name.stripPrefix("\"").stripSuffix("\""))
            .distinct.toSeq

    private def checkTraceEvents(code: String, filename: String = "test")(expected: Set[TraceEvent]): Unit =
        compileWithTracer(code, filename = filename, afterPhase = "typer"): events =>
            missing = expected.diff(events.toSet)

            def showFound =
                events.groupBy(_.category).collect:
                    case (category, events) if expected.exists(_.category == category): s"- {category}: [{events.map(_.name).mkString(", ")}]"
                .mkString("\n")

            assert(
                missing.isEmpty,
                s"Missing {missing.size} names [{missing.mkString(", ")}] in events, got:\n{showFound}"
            )
