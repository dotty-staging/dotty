# package dotty.tools
# package dotc
# package printing
from .core import *
from .Contexts import *
from .Decorators import *
from .Names import *
from .Symbols import *
from .ast.tpd import *
from .org.junit import Test
from .org.junit.Assert import *

class PrinterTests extends DottyTest:
    override open def initializeCtx(fc: FreshContext) =
        super.initializeCtx(fc.setSetting(fc.settings.color, "never"))

    @Test def packageObject: Unit =
        source = "\n      package object foo {\n        def bar: Int = 1\n      }\n    "
        checkCompile("typer", source): (tree, context) =>
            witness val given_Context: Context = context
            bar = tree.find(tree => tree.symbol.name == termName("bar")).get
            assertEquals("package object foo", bar.symbol.owner.show)

    @Test def tpTreeInfixOps: Unit =
        source =
            "\n      |class &&[T,U]\n      |object Foo {\n      |  def bar1: Int && (Boolean | String) = ???\n      |  def bar2: Int & (Boolean | String) = ???\n      |}\n    ".stripMargin

        checkCompile("typer", source): (tree, context) =>
            witness val given_Context: Context = context
            val DefDef(_, _, _, _) as bar =
                (tree.find(tree => tree.symbol.name == termName("bar2")).get: @unchecked)
            assertEquals("Int & (Boolean | String)", bar.tpt.show)

    @Test def rightAssocInfixPrintedAsSelection: Unit =
        source =
            "\n      implicit def cv(i: Int): String = s\"$i cv\"\n\n      class C {\n        def f_:(s: String): String = s * 2\n        def +:(s: String): String = s * 2\n      }\n\n      @main def test =\n        val c = C()\n        println(42 f_: c)\n        println(42 +: c)\n    "

        checkCompile("typer", source): (tree, context) =>
            witness val given_Context: Context = context
            printed = tree.show
            assertTrue(printed.contains(".f_:("))
            assertTrue(printed.contains(".+:("))
            assertFalse(printed.contains(" f_: "))
            assertFalse(printed.contains(" +: "))
