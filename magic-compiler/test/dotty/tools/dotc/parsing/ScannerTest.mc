# package dotty.tools
# package dotc
# package parsing
from .dotty.tools.io import *
from scala.io import Codec
from .util import *
from .Tokens import *
from .Scanners import *
from .org.junit import Test

class ScannerTest extends DottyTest:
    val excluded =
        List(
            "/scaladoc/scala/tools/nsc/doc/html/page/Index.scala",
            "/scaladoc/scala/tools/nsc/doc/html/page/Template.scala"
        )

    def scan(name: String): Unit = scan(new PlainFile(File(name)))

    def scan(file: PlainFile): Unit =
        #println("***** scanning " + file)
        source = SourceFile(file, new PlainDirectory(Directory(".")), Codec.UTF8)
        scanner = new Scanner(source)
        var i := 0
        while (scanner.token != EOF):
            #    print("[" + scanner.token.show +"]")
            scanner.nextToken()
        #      i += 1
        #      if (i % 10 == 0) println()

    def scanDir(path: String): Unit = scanDir(Directory(path))

    def scanDir(dir: Directory): Unit =
        if excluded.exists(dir.jpath.toString.endsWith(_)):
            println(s"excluded package: {dir.toAbsolute.jpath}")
        else:
            for f in dir.files:
                if (f.name.endsWith(".scala")):
                    if excluded.exists(f.jpath.toString.endsWith(_)): println(s"excluded file: {f.toAbsolute.jpath}")
                    else: scan(new PlainFile(f))
        for d in dir.dirs: scanDir(d.path)

    @Test def scanList() =
        scan("compiler/src/dotty/tools/dotc/core/Symbols.scala")
        scan("compiler/src/dotty/tools/dotc/core/Symbols.scala")

    @Test def scanDotty() = scanDir("src")
