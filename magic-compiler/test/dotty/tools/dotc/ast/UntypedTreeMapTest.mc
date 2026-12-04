# package dotty.tools
# package dotc
# package ast
from .org.junit import Test
from .org.junit.Assert import *
from .dotc.core.Contexts import *
from .dotc.parsing.Parsers import Parser
from .dotc.util import SourceFile

class UntpdTreeMapTest extends DottyTest:
    from .untpd import *

    def parse(code: String): Tree =
        val (_, stats) = new Parser(SourceFile.virtual("<meta>", code)).templateStatSeq()
        match stats:
        case List(stat): stat
        case stats: untpd.Thicket(stats)

    @Test def testMapInterpolatedString =
        tree = parse(" q\"hello ${2017}!\" ")

        identity =
            new UntypedTreeMap:
                override def transform(tree: Tree)(using Context): Tree =
                    match tree:
                    case _: super.transform(tree)

        assertEquals(tree.toString, identity.transform(tree).toString)
