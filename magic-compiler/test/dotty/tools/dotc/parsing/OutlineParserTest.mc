# package dotty.tools
# package dotc
# package parsing
from .ast.untpd import *
from .util import SourceFile
from .org.junit import Test

class OutlineParserTest extends DottyTest:
    def parseOutline(code: String): Tree =
        source = SourceFile.virtual("<code>", code)
        parser = new Parsers.OutlineParser(source)
        parser.parse()

    @Test def `outline parser handles simple val`: Unit =
        code = "val x = 42"
        parseOutline(code)

    @Test def `outline parser handles simple string interpolation`: Unit =
        code = "val x = s\"hello $name\""
        parseOutline(code)

    @Test def `outline parser handles string interpolation with block expression`: Unit =
        code = "val x = s\"hello ${name.toString}\""
        parseOutline(code)

    @Test def `outline parser handles raw string interpolation with complex expression`: Unit =
        # This is the actual failing case from compiler/test/dotty/tools/utils.scala
        code =
            "val toolArg = raw\"(?://|/\\*| \\*) ?(?i:(${ToolName.values.mkString(\"|\")})):((?:[^*]|\\*(?!/))*)\".r.unanchored"

        parseOutline(code)

    @Test def `outline parser handles multiline string interpolation`: Unit =
        tq = "\"\"\""
        code = s"val x = s{tq}hello ${{name.toString}}{tq}"
        parseOutline(code)

    @Test def `outline parser handles string interpolation with nested braces`: Unit =
        code = "val x = s\"result: ${list.map { x => x + 1 }.mkString}\""
        parseOutline(code)
