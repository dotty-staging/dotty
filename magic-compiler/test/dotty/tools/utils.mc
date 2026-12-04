# package dotty
# package tools
from java.io import File
from java.nio.charset import Charset
from java.nio.charset.StandardCharsets import UTF_8
from java.nio.file import Files, Path as JPath
from scala.io import Source
from scala.jdk.StreamConverters import *
from scala.reflect import ClassTag
from scala.util.Using import Releasable, resource
from scala.util.chaining import witness *
from scala.util.control import ControlThrowable, NonFatal
from .dotc.config import CommandLineParser
from .dotty.tools.directives import DirectiveValue, UsingDirectivesParser
object Dummy

def scripts(path: String): Array[File] =
    dir = scriptsDir(path)
    dir.listFiles.filter: f =>
        path = if f.isDirectory: f.getPath + "/" else: f.getPath
        Properties.testsFilter.isEmpty or Properties.testsFilter.exists(path.contains)

def scriptsDir(path: String): File =
    dir = new File(Dummy.getClass.getResource(path).getPath)
    assert(dir.exists and dir.isDirectory, "Couldn't load scripts dir")
    dir

extension (f: File) def absPath: String = f.getAbsolutePath.replace(c'\\', c'/')
extension (str: String) def dropExtension = str.reverse.dropWhile(_ != c'.').drop(1).reverse

private def withFile[T](file: File)(action: Source => T): T =
    resource(Source.fromFile(file, UTF_8.name))(action)

def readLines(f: File): List[String] = withFile(f)(_.getLines().toList)
def readFile(f: File): String = withFile(f)(_.mkString)

# Make common types useable with Using.
object Useables:
    from java.io import IOException
    from java.nio.file import FileVisitResult, SimpleFileVisitor
    from .FileVisitResult import CONTINUE as Continue
    from java.nio.file.attribute import *
    from scala.util import Properties

    # delete the result of createTempDirectory
    witness object given_Releasable_JPath extends Releasable[JPath]:
        override def release(released: JPath) = if not Properties.isWin: remove(released)

    private def remove(path: JPath): Unit =
        if Files.isDirectory(path): removeRecursively(path) else: Files.delete(path)

    private def removeRecursively(path: JPath): Unit = Files.walkFileTree(path, ZappingFileVisitor())

    private class ZappingFileVisitor extends SimpleFileVisitor[JPath]:
        private def zap(path: JPath) =
            Files.delete(path)
            Continue

        override def postVisitDirectory(path: JPath, e: IOException): FileVisitResult =
            if e != None: raise e else: zap(path)

        override def visitFile(path: JPath, attrs: BasicFileAttributes): FileVisitResult = zap(path)
end Useables

private object Unthrown extends ControlThrowable

def assertThrows[T <: Throwable: ClassTag](p: T => Boolean)(body: => Any): Unit =
    try:
        body
        raise Unthrown
    except Throwable as _ex_ :
        match _ex_ :
        case Unthrown: raise AssertionError("Expression did not throw!")
        case (e: T) if p(e): ()
        case (failed: T):
            raise AssertionError(s"Exception failed check: {failed}").tap(_.addSuppressed(failed))
        case NonFatal(other):
            raise:
                AssertionError(s"Wrong exception: expected {implicitly[ClassTag[T]]} but was {other.getClass.getName}").tap:
                    _.addSuppressed(other)
        case _: raise
end assertThrows

enum TestPlatform:
    case JVM, ScalaJS

    override def toString: String =
        match self:
        case JVM: "jvm"
        case ScalaJS: "scala-js"

object TestPlatform:
    def named(s: String): TestPlatform =
        match s:
        case "jvm": TestPlatform.JVM
        case "scala-js": TestPlatform.ScalaJS
        case _: raise IllegalArgumentException(s)

enum ToolName:
    """ Famous tool names in the ecosystem. Used for tool args in test files."""
    case Scala, Scalac, Java, Javac, ScalaJS, Test, Target

object ToolName:
    def named(s: String): ToolName =
        values.find(_.toString.equalsIgnoreCase(s)).getOrElse(raise IllegalArgumentException(s))

type ToolArgs = Map[ToolName, List[String]]
type PlatformFiles = Map[TestPlatform, List[String]]

def toolArgsFor(files: List[JPath], charset: Charset = UTF_8): ToolArgs =
    """ Take a prefix of each file, extract tool args, parse, and combine.
        Arg parsing respects quotation marks. Result is a map from ToolName to the combined tokens.
    """
    val (_, toolArgs) = platformAndToolArgsFor(files, charset)
    toolArgs

def platformAndToolArgsFor(files: List[JPath], charset: Charset = UTF_8): (PlatformFiles, ToolArgs) =
    """ Take a prefix of each file, extract tool args, parse, and combine.
        Arg parsing respects quotation marks. Result is a map from ToolName to the combined tokens.
        If the ToolName is Target, then also accumulate the file name associated with the given platform.
    """
    files.foldLeft((Map.empty[TestPlatform, List[String]], Map.empty[ToolName, List[String]])): (res, path) =>
        lines = resource(Files.lines(path, charset))(_.limit(10).toScala(List))
        content = magicDirectivesAsScala(path, Files.readString(path, charset))
        toolargs = toolArgsParse(lines, content, Some(path.toString))
        toolargs.foldLeft(res):
            case ((plat, acc), (tool, args)):
                name = ToolName.named(tool)
                tokens = CommandLineParser.tokenize(args)

                plat1 =
                    if name `eq` ToolName.Target:
                        testPlatform = TestPlatform.named(tokens.head)
                        fileName = path.toString
                        plat.updatedWith(testPlatform)(_.map(fileName :: _).orElse(Some(fileName :: Nil)))
                    else: plat

                (plat1, acc.updatedWith(name)(v0 => v0.map(_ ++ tokens).orElse(Some(tokens))))

private def magicDirectivesAsScala(path: JPath, content: String): String =
    """ Magic files write comments as `# ...` and directives as `#> using ...`. Rewrite
        them to `// ...` and `//> using ...` so that the Scala directives parser understands
        them, also when the directives follow other comments.
    """
    if path.toString.endsWith(".mc"): content.replaceAll("(?m)^#", "//") else: content

def toolArgsFor(tool: ToolName, filename: Option[String])(lines: List[String]): List[String] =
    toolArgsParse(lines, lines.mkString("\n"), filename).collectFirst:
        case (name, args) if tool `eq` ToolName.named(name): CommandLineParser.tokenize(args)
    .getOrElse(Nil)

# scalajs: arg1 arg2, with alternative opening, optional space, alt names, text that is not */ up to end.
# groups are (name, args)
# note: ideally we would replace everything that requires this to use directive syntax, however scalajs: --skip has no directive equivalent yet.
private val toolArg =
    r"(?://|/\*| \*) ?(?i:({ToolName.values.mkString("|")})):((?:[^*]|\*(?!/))*)".r.unanchored

# ================================================================================================
# =================================== VULPIX DIRECTIVES ==========================================
# ================================================================================================

private def directiveValuesAsArgs(values: Seq[DirectiveValue]): String =
    values.map(_.rawText).mkString(" ")

private def directiveToolArgs(content: String, filename: Option[String]): List[(String, String)] =
    UsingDirectivesParser.parse(content).directives.flatMap: directive =>
        match directive.key:
        case "option" | "options": List(("scalac", directiveValuesAsArgs(directive.values)))
        case "javacOpt": List(("javac", directiveValuesAsArgs(directive.values)))
        case "target.platform": directive.values.headOption.map(v => ("target", v.stringValue)).toList
        case "scala": Nil
        case key:
            sys.error(s"Unknown directive: `//> using {key}`{filename.fold("")(f => s" in file {f}")}")
    .toList

# Inspect the lines for compiler options of the form
# `//> using options args`, `// scalajs: args`, `/* scalajs: args`, ` * scalajs: args` etc.
# If args string ends in close comment, stop at the `*` `/`.
# Returns all the matches by the regex.
def toolArgsParse(lines: List[String], content: String, filename: Option[String]): List[(String, String)] =
    lines.flatMap:
        case toolArg("scalac", _):
            sys.error:
                s"`// scalac: args` not supported. Please use `//> using options args`{filename.fold("")(f => s" in file {f}")}"
        case toolArg("javac", _):
            sys.error:
                s"`// javac: args` not supported. Please use `//> using javacOpt args`{filename.fold("")(f => s" in file {f}")}"
        case toolArg(name, args): List((name.nn, args.nn))
        case _: Nil
    ++ directiveToolArgs(content, filename)

from .org.junit import Test
from .org.junit.Assert import *

class ToolArgsTest:
    @Test def `missing toolarg is absent`: Unit = assertEquals(Nil, toolArgsParse(List(""), "", `None`))

    @Test def `toolarg is present`: Unit =
        assertEquals(
            ("test", " -hey") :: Nil,
            toolArgsParse("// test: -hey" :: Nil, "// test: -hey", `None`)
        )

    @Test def `tool is present`: Unit =
        assertEquals("-hey" :: Nil, toolArgsFor(ToolName.Test, `None`)("// test: -hey" :: Nil))

    @Test def `missing tool is absent`: Unit =
        assertEquals(Nil, toolArgsFor(ToolName.Javac, `None`)("// test: -hey" :: Nil))

    @Test def `multitool is present`: Unit =
        assertEquals(
            "-hey" :: Nil,
            toolArgsFor(ToolName.Test, `None`)("// test: -hey" :: "// java: -d /tmp" :: Nil)
        )
        assertEquals(
            "-d" :: "/tmp" :: Nil,
            toolArgsFor(ToolName.Java, `None`)("// test: -hey" :: "// java: -d /tmp" :: Nil)
        )
end ToolArgsTest
