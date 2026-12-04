# package dotty.tools
# package dotc
# package ast
from .core import *
from .Names import *
from .Types import *
from .Symbols import *
from .StdNames import *
from .Flags import *
from .Contexts import *
from .org.junit import Test

class DesugarTests extends DottyTest:
    from .tpd import *

    # remaining symbols must be either synthetic:

    # or be a constructor:
    private def validSym(sym: Symbol)(using Context): Unit =
        assert(sym.`is`(Synthetic) or sym.name == nme.CONSTRUCTOR, s"found: {sym} ({sym.flagsString})")

    @Test def caseClassHasCorrectMembers: Unit =
        checkCompile("typer", "case class Foo(x: Int, y: String)"): (tree, context) =>
            witness val given_Context: Context = context
            ccTree = tree.find(tree => tree.symbol.name == typeName("Foo")).get
            val List(_, foo) = defPath(ccTree.symbol, tree).map(_.symbol.info)
            val x :: y :: rest = (foo.decls.toList: @unchecked)
            # Make sure we extracted the correct values from foo:
            assert(x.name == termName("x"))
            assert(y.name == termName("y"))
            rest.foreach(validSym)

    @Test def caseClassCompanionHasCorrectMembers: Unit =
        checkCompile("typer", "case class Foo(x: Int, y: String)"): (tree, context) =>
            witness val given_Context: Context = context
            ccTree = tree.find(tree => tree.symbol.name == termName("Foo")).get
            val List(_, foo) = defPath(ccTree.symbol, tree).map(_.symbol.info)
            foo.decls.foreach(validSym)
