# package dotty.tools
# package dotc
# package parsing
from .ast.Trees import *
from .core.Contexts import Context

trait DocstringTest extends DottyTest:
    def checkDocString(actual: Option[String], expected: String): Unit =
        match actual:
        case Some(str):
            assert(str == expected, s"Docstring: \"{str}\" didn't match expected \"{expected}\"")
        case `None`: assert(False, s"No docstring found, expected: \"{expected}\"")

    def expectNoDocString(doc: Option[String]): Unit =
        doc.fold(())(d => assert(False, s"Expected not to find a docstring, but found: \"{d}\""))

    def defaultAssertion: PartialFunction[Any, Unit] =
        case (t: Tree[Untyped]): assert(False, s"Couldn't match resulting AST to expected AST in: {t.show}")
        case x: assert(False, s"Couldn't match resulting AST to expected AST in: {x}")

    def checkFrontend(source: String)(docAssert: PartialFunction[Tree[Untyped], Unit]): Unit =
        checkCompile("typer", source): (_, ctx) =>
            witness val c: Context = ctx
            (docAssert `orElse` defaultAssertion)(ctx.compilationUnit.untpdTree)
