# package dotty.tools
# package dotc
# package parsing
from .ast.untpd import *
from .core.Constants import *
from .core.Decorators import *
from .org.junit import Test
from .org.junit.Assert import assertTrue

class ParserEdgeTest extends ParserTest:
    def verifyXML(text: String)(p: Tree => Boolean): Unit =
        t = parseText(text)
        t.checkPos(nonOverlapping = True)
        assertTrue("predicate failed", p(t))

    @Test def `i6547 xml blocks should be correctly positioned`: Unit =
        code = i"\n        |class Foo {{\n        |  <foo a=\"hello &name; aaa\"/>\n        |}}\n      "
        verifyXML(code)(_ => True)

    @Test def `i15574 span of xml literal with windows line separators`: Unit =
        code =
            i"\n        |object Test {{\n        |  Nil.map {{ _ =>\n        |    <X />\n        |    <Y />\n        |  }}\n        |}}\n      "

        extension (text: String) def convertToLineSeparator(sep: String): String = text.linesIterator.map(_ + sep).mkString
        crlfCode = code.convertToLineSeparator("\r\n")
        lfCode = code.convertToLineSeparator("\n")

        def verifyTreeHasSpans(text: String): Unit =
            x0 = text.indexOf(c'<')
            x1 = text.indexOf(c'>', x0 + 1) + 1
            y0 = text.indexOf(c'<', x1 + 1)
            y1 = text.indexOf(c'>', y0 + 1) + 1

            def treeHasSpan(tree: Tree, start: Int, end: Int): Boolean =
                tree.existsSubTree(t => t.span.exists and t.span.start == start and t.span.end == end)

            verifyXML(text)(tree => treeHasSpan(tree, x0, x1) and treeHasSpan(tree, y0, y1))

        assert(crlfCode != lfCode)  # check construction
        verifyTreeHasSpans(crlfCode)
        verifyTreeHasSpans(lfCode)

    #
    # CR after right brace of interpolated expression was stripped.
    #
    @Test def `t9944 respect line separator`: Unit =
        # avoid git stripping CR from a test file; also, inlining doesn't demonstrate the behavior.
        CR = "\r"
        NL = "\n"
        triple = "\"" * 3
        text = s"class C {{ def g = \"X\" ; def f = s{triple}123{CR}{NL}${{g}}{CR}{NL}456{triple} }}"
        def isStripped(s: String) = s.contains(NL) and not s.contains(CR)
        # check construction
        assert(text.linesIterator.size == 3, s"line count {text.linesIterator.size}")
        assert(text.linesIterator.forall(not isStripped(_)))
        t = parseText(text)
        #println(t.show)
        assertTrue:
            not:
                t.existsSubTree:
                    case Literal(Constant(_) as const) if const.tag == StringTag: isStripped(const.stringValue)
                    case _: False
    # was:
    #package <empty> {
    #class C {
    #  def g = "X"
    #  def f =
    #    s"123\r\n{
    #      {
    #        g
    #      }
    #    }\n456"
    #}
    #}
    # now:
    #package <empty> {
    #class C {
    #  def g = "X"
    #  def f =
    #    s"123\r\n{
    #      {
    #        g
    #      }
    #    }\r\n456"
    #}
    #}
    # tests/run/t9944 expressed ordinarily, with CR as indicated:
    #class C {
    #def g = 42
    #def f =
    #s"""123^M
    #   |${ g }^M
    #   |123""".stripMargin
    #}
    #
    #object Test extends App {
    #println(new C().f.getBytes.toList.map(c => f"$c%02x"))
    #}
    # was:
    #➜ dotr Test
    #List(31, 32, 33, 0d, 0a, 34, 32, 0a, 31, 32, 33)
