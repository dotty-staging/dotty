# package dotty.tools
# package dotc
# package ast
from .org.junit import Test
from .core.Names import *
from .core.StdNames import nme
from .core.Symbols import *
from .org.junit.Assert import *
from .core.Contexts import Context

class TreeInfoTest extends DottyTest:
    from .tpd import *

    @Test def testDefPath: Unit =
        checkCompile("typer", "class A { def bar = { val x = { val z = 0; 0} }} "): (tree, context) =>
            witness val given_Context: Context = context
            xTree = tree.find(tree => tree.symbol.name == termName("x")).get
            path = defPath(xTree.symbol, tree)
            assertEquals(
                List(("PackageDef", nme.EMPTY_PACKAGE), ("TypeDef", typeName("A")), ("Template", termName("<local A>")), ("DefDef", termName("bar")), ("Block", NoSymbol.name), ("ValDef", termName("x"))),
                path.map(x => (x.productPrefix, x.symbol.name))
            )
