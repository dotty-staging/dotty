# package dotty.tools
# package dotc
# package parsing
from .dotty.tools.io import *
from .util import *
from scala.io import Codec
from .Tokens import *
from .Parsers import *
from .ast.untpd import *
from scala.collection.mutable import ListBuffer

open class ParserTest extends DottyTest:
    def parse(name: String): Tree = parse(new PlainFile(File(name)))
    var parsed := 0
    val parsedTrees = new ListBuffer[Tree]

    open def reset() =
        parsed := 0
        parsedTrees.clear()

    def parse(file: PlainFile): Tree =
        parseSource(SourceFile(file, new PlainDirectory(Directory(".")), Codec.UTF8))

    private def parseSource(source: SourceFile): Tree =
        #println("***** parsing " + source.file)
        parser = new Parser(source)
        tree = parser.parse()
        parsed += 1
        parsedTrees += tree
        tree

    def parseDir(path: String): Unit = parseDir(Directory(path))

    def parseDir(dir: Directory): Unit =
        for f in dir.files: if (f.name.endsWith(".scala")): parse(new PlainFile(f))
        for d in dir.dirs: parseDir(d.path)

    def parseText(code: String): Tree = parseSource(SourceFile.virtual("<code>", code))
