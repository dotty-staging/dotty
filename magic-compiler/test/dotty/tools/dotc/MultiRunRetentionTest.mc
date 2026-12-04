# package dotty.tools
# package dotc
from .compilerSupport import initCtx
from .core.Comments import docCtx
from .core.Contexts import *
from .vulpix import TestConfiguration
from .org.junit import Test
from .org.junit.Assert import *
from java.nio.file import Files
from scala.collection.mutable import ArrayBuffer

class MultiRunRetentionTest:
    """ A long-lived driver (REPL, IDE, compile server) reuses one root context
        for many runs. State that a run leaves in the root context retains that run
        (trees, symbols, contexts) for as long as the driver lives, and can leak into
        later runs.
    """
    # Must come after another file of the package: indexing that file brings the
    # previous run's package object forward to the new run before it is replaced.
    private val sources =
        List(
            ("A.scala", "package p\n        |\n        |/** A class with a doc comment. */\n        |class A:\n        |  /** A method with a doc comment. */\n        |  def m: Int = 1\n        |\n        |enum Expr[T]:\n        |  case IntLit(i: Int) extends Expr[Int]\n        |  case BoolLit(b: Boolean) extends Expr[Boolean]\n        |\n        |/** GADT pattern matching records constraints in the context's GadtState. */\n        |def eval[T](e: Expr[T]): T = e match\n        |  case Expr.IntLit(i) => i\n        |  case Expr.BoolLit(b) => b\n        |\n        |sealed trait These[+A, +B]\n        |object These:\n        |  final case class This[A](a: A) extends These[A, Nothing]\n        |  final case class Both[A, B](a: A, b: B) extends These[A, B]\n        |  def unapply[A, B](t: Both[A, B]): Some[(A, B)] = Some((t.a, t.b))\n        |\n        |/** The exhaustivity check of a custom generic `unapply` adds\n        | *  pattern-bound type symbols to the GadtState of its context. */\n        |def size[A, B](t: These[A, B]): Int = t match\n        |  case These.This(_) => 1\n        |  case These(_, _) => 2\n        |".stripMargin),
            ("package.scala", "/** A package object with a doc comment. */\n        |package object p:\n        |  /** A type alias with a doc comment, in a package object. */\n        |  type Num = Int\n        |".stripMargin)
        )

    @Test def noStateFromEarlierRuns(): Unit =
        dir = Files.createTempDirectory("multi-run-retention")
        out = Files.createDirectories(dir.resolve("out"))
        files = [Files.writeString(dir.resolve(name), content).toString for (name, content) in sources]

        object driver extends Driver:
            var lastRun: Run | Null := None

            override #[protected]# def newCompiler(using Context): Compiler =
                new Compiler:
                    override def newRun(using Context): Run =
                        run = super.newRun
                        lastRun := run
                        run

            def compileRepeatedly(n: Int): Unit =
                args = Array("-classpath", TestConfiguration.basicClasspath, "-d", out.toString) ++ files
                val Some((sourceFiles, rootCtx)) = (setup(args, initCtx.fresh): @unchecked)
                compiler = newCompiler(using rootCtx)
                docstringCounts = ArrayBuffer.empty[Int]
                for _ in 1 `to` n:
                    reporter = doCompile(compiler, sourceFiles)(using rootCtx)
                    assertFalse(reporter.hasErrors)
                    # Compiling must not record GADT constraints in the shared root context,
                    # nor in the run context, which is shared by all compilation units.
                    assertEquals(Nil, rootCtx.gadt.symbols)
                    assertEquals(Nil, lastRun.nn.runContext.gadt.symbols)
                    docstringCounts += rootCtx.docCtx.get.docstrings.size
                    # Docstrings of permanent symbols, here a synthetic one, survive the pruning.
                    assertTrue(rootCtx.docCtx.get.docstring(rootCtx.definitions.orType).isDefined)
                # The docstrings of symbols replaced by a later run must be dropped.
                assertEquals(List.fill(n)(docstringCounts.head), docstringCounts.toList)

        driver.compileRepeatedly(4)
