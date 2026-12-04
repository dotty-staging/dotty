# package dotty.tools.dotc.core
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.Symbols import *
from .org.junit.Assert import *
from .org.junit import Test
from .dotty.tools import DottyTest

class SealedDescendantsTest extends DottyTest:
    @Test def zincIssue979: Unit =
        source =
            "\n      sealed trait Z\n      sealed trait A extends Z\n      class B extends A\n      class C extends A\n      class D extends A\n      "

        expectedDescendents(source, "Z", "Z" :: "A" :: "B" :: "C" :: "D" :: Nil)
    end zincIssue979

    @Test def enumOpt: Unit =
        source = "\n      enum Opt[+T] {\n        case Some(t: T)\n        case None\n      }\n      "
        expectedDescendents(source, "Opt", "Opt" :: "Some" :: "None.type" :: Nil)
    end enumOpt

    @Test def javaEnum: Unit =
        expectedDescendents(
            "java.util.concurrent.TimeUnit",
            "TimeUnit" :: "NANOSECONDS.type" :: "MICROSECONDS.type" :: "MILLISECONDS.type" :: "SECONDS.type" :: "MINUTES.type" :: "HOURS.type" :: "DAYS.type" :: Nil
        )

    @Test def hierarchicalSharedChildren: Unit =
        # Q is a child of both Z and A and should appear once
        # X is a child of both A and Q and should appear once
        source =
            "\n      sealed trait Z\n      sealed trait A extends Z\n      sealed trait Q extends A with Z\n      trait X extends A with Q\n      case object Y extends Q\n      "

        expectedDescendents(source, "Z", "Z" :: "A" :: "Q" :: "X" :: "Y.type" :: Nil)
    end hierarchicalSharedChildren

    @Test def hierarchicalSharedChildrenB: Unit =
        source =
            "\n      sealed trait Z\n      case object A extends Z with D with E\n      sealed trait B extends Z\n      trait C extends B\n      sealed trait D extends B\n      sealed trait E extends D\n      "

        expectedDescendents(source, "Z", "Z" :: "A.type" :: "B" :: "C" :: "D" :: "E" :: Nil)
    end hierarchicalSharedChildrenB

    def assertMatchingDescenants(rootCls: Symbol, expected: List[String])(using Context): Unit =
        descendents = rootCls.sealedDescendants.map(sym => s"{sym.name}{if (sym.isTerm): ".type" else: ""}")
        assertEquals(expected.toString, descendents.toString)

    def expectedDescendents(root: String, expected: List[String]): Unit =
        exploreRootNoSource(root)(assertMatchingDescenants(_, expected))

    def expectedDescendents(source: String, root: String, expected: List[String]): Unit =
        exploreRoot(source, root)(assertMatchingDescenants(_, expected))

    def exploreRootNoSource(root: String)(op: Context ?=> ClassSymbol => Unit) =
        source1 =
            s"package testsealeddescendants\n                    |object Foo {{ def foo: {root} = ??? }}".stripMargin

        checkCompile("typer", source1): (_, context) =>
            witness val given_Context: Context = context
            op(requiredClass(root))

    def exploreRoot(source: String, root: String)(op: Context ?=> ClassSymbol => Unit) =
        source0 = source.linesIterator.map(_.trim).mkString("\n|")
        source1 = s"package testsealeddescendants\n                     |{source0}".stripMargin
        checkCompile("typer", source1): (_, context) =>
            witness val given_Context: Context = context
            op(requiredClass(s"testsealeddescendants.{root}"))
