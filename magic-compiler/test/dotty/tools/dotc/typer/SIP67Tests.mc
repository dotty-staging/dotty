# package dotty.tools.dotc.typer
from .dotty.tools import DottyTest
from .dotty.tools.dotc.core.Contexts import *
from .org.junit import Test
from .org.junit.Assert import fail

class SIP67Tests extends DottyTest:
    private def checkNoErrors(source: String): Unit =
        ctx = checkCompile("typer", source)((_, _) => ())
        if ctx.reporter.hasErrors: fail("Unexpected compilation errors were reported")

    @Test def sip67test1: Unit =
        checkNoErrors:
            "\n      import scala.language.strictEquality\n\n      enum Foo:\n        case Bar\n\n      val _ =\n        (??? : Foo) match\n          case Foo.Bar =>\n      "

    @Test def sip67test2: Unit =
        checkNoErrors:
            "\n      import scala.language.strictEquality\n\n      sealed trait Foo\n      object Foo:\n        object Bar extends Foo\n\n      val _ =\n        (??? : Foo) match\n          case Foo.Bar =>\n      "

    @Test def sip67test3: Unit =
        checkNoErrors:
            "\n      import scala.language.strictEquality\n\n      sealed trait Foo[A]\n      object Foo:\n        object Bar extends Foo[Int]\n\n      def a[A](a: Foo[A]) =\n        a match\n          case Foo.Bar =>\n      "
