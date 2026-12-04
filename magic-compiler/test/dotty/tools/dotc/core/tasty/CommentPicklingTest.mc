# package dotty.tools.dotc.core.tasty
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.ast.tpd import find
from .dotty.tools.dotc import Driver, Main
from .dotty.tools.dotc.core.Comments import docCtx
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.Decorators import toTermName, toTypeName
from .dotty.tools.dotc.core.Names import Name
from .dotty.tools.dotc.interfaces.Diagnostic import ERROR
from .dotty.tools.dotc.reporting import TestReporter
from .dotty.tools.io import Directory, File, Path
from .dotty.tools.vulpix import TestConfiguration
from .org.junit import Test
from .org.junit.Assert import assertEquals, assertFalse, fail
from .dotty.tools.io import AbstractFile

class CommentPicklingTest:
    val compileOptions = TestConfiguration.defaultOptions `and` "-Ykeep-comments" `and` "-Yemit-tasty"
    val unpickleOptions = TestConfiguration.defaultOptions

    @Test def commentOnDef: Unit =
        sources = "object A { /** foo */ def bar = 2 }" :: Nil
        compileAndCheckComment(sources, "bar".toTermName, Some("/** foo */"))

    @Test def commentOnVal: Unit =
        sources = "object A { /** foo */ val bar = 2 }" :: Nil
        compileAndCheckComment(sources, "bar".toTermName, Some("/** foo */"))

    @Test def commentLocalVal: Unit =
        sources = "object A { def buzz = { /** foo */ val bar = 3 } }" :: Nil
        compileAndCheckComment(sources, "bar".toTermName, Some("/** foo */"))

    @Test def commentLocalDef: Unit =
        sources = "object A { def buzz = { /** foo */ def bar = 5 } }" :: Nil
        compileAndCheckComment(sources, "bar".toTermName, Some("/** foo */"))

    @Test def commentOnClass: Unit =
        sources = "/** foo */ class A" :: Nil
        compileAndCheckComment(sources, "A".toTypeName, Some("/** foo */"))

    @Test def commentOnObject: Unit =
        sources = "/** foo */ object A" :: Nil
        compileAndCheckComment(sources, "A".toTermName, Some("/** foo */"))

    @Test def commentOnlazyVal: Unit =
        sources = "class A { /** foo */ lazy val buzz = 2 }" :: Nil
        compileAndCheckComment(sources, "buzz".toTermName, Some("/** foo */"))

    private def compileAndCheckComment(sources: List[String], treeName: Name, expectedComment: Option[String]): Unit =
        compileAndUnpickle(sources): (trees, ctx) =>
            match findTreeNamed(treeName)(trees, ctx):
            case Some(md: tpd.MemberDef):
                symbol = md.symbol(using ctx)
                comment = [comment.raw for docCtx in ctx.docCtx for comment in docCtx.docstring(symbol)]
                assertEquals(expectedComment, comment)
            case other: fail(s"Unexpected: {other}")

    private def findTreeNamed(name: Name)(trees: List[tpd.Tree], ctx: Context): Option[tpd.MemberDef] =
        witness val _ctx: Context = ctx
        trees.flatMap:
            _.find:
                case (md: tpd.MemberDef): md.name == name
                case _: False
            .map(_.asInstanceOf[tpd.MemberDef]).toList
        .headOption

    private def compileAndUnpickle[T](sources: List[String])(fn: (List[tpd.Tree], Context) => T) =
        Directory.inTempDirectory: tmp =>
            sourceFiles =
                sources.zipWithIndex.map:
                    case (src, id):
                        path = tmp./(File(s"Src{id}.scala")).toAbsolute
                        path.writeAll(src)
                        path.toString

            out = tmp./("out")
            out.createDirectory()
            options = compileOptions.`and`("-d", out.toAbsolute.toString).`and`(*sourceFiles)
            reporter = TestReporter.reporter(System.out, logLevel = ERROR)
            Main.process(options.all, reporter)
            assertFalse("Compilation failed.", reporter.hasErrors)
            tastyFiles = out.walkFilter(f => f.isFile and f.ext.isTasty).map(_.toFile).toList
            unpicklingOptions = unpickleOptions.withClasspath(out.toAbsolute.toString).`and`("dummy")  # Need to pass a dummy source file name
            unpicklingDriver = new UnpicklingDriver
            unpicklingDriver.unpickle(unpicklingOptions.all, tastyFiles)(fn)

    private class UnpicklingDriver extends Driver:
        override def initCtx =
            ctx = super.initCtx.fresh
            ctx.setSetting(ctx.settings.XreadComments, True)
            ctx

        def unpickle[T](args: Array[String], files: List[File])(fn: (List[tpd.Tree], Context) => T): T =
            witness val ctx: Context = setup(args, initCtx).map(_._2).getOrElse(initCtx)
            ctx.initialize()

            trees =
                files.flatMap: f =>
                    unpickler = new DottyUnpickler(AbstractFile.getFile(f.jpath).nn, isBestEffortTasty = False)
                    unpickler.enter(roots = Set.empty)
                    unpickler.rootTrees(using ctx)

            fn(trees, ctx)
