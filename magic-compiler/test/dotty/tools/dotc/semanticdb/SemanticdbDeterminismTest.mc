# package dotty.tools.dotc.semanticdb
from java.nio.file import Files, Path
from .org.junit.Assert import *
from .org.junit import Test
from .dotty.tools.dotc import Main
from .dotty.tools.vulpix import TestConfiguration

class SemanticdbDeterminismTest:
    """ SemanticDB output must not depend on hash codes, which differ from one compile to the
        next in the same JVM (`Name`s hash by identity). Refinements and lambda parameters of
        polymorphic function types are numbered as `localN` through `TypeOps.fakeSymbols`.
    """
    private val source =
        "object O:\n      |  val v = [T] => (y: T) => (x: y.type) => 3\n      |  val u = [T] => (y: T) => (x: y.type) => 3\n      |  def m = v(u)\n      |  type F = [X] => (x: X, y: Int) => X\n      |  val f: F = [X] => (x: X, y: Int) => x\n      |".stripMargin

    private def compile(src: Path): Array[Byte] =
        out = Files.createTempDirectory("semanticdb-determinism")

        reporter =
            Main.process:
                Array(
                    "-Xsemanticdb",
                    "-sourceroot",
                    src.getParent.toString,
                    "-semanticdb-target",
                    out.toString,
                    "-d",
                    out.toString,
                    "-classpath",
                    TestConfiguration.basicClasspath,
                    src.toString
                )

        assertFalse("compilation failed", reporter.hasErrors)
        Files.readAllBytes(out.resolve("META-INF/semanticdb/O.scala.semanticdb"))

    @Test def sameOutputWhenCompiledRepeatedly: Unit =
        dir = Files.createTempDirectory("semanticdb-determinism-src")
        src = Files.writeString(dir.resolve("O.scala"), source)
        first = compile(src)
        for i in 1 `to` 10:
            assertArrayEquals(s"compile #{i + 1} differs from the first", first, compile(src))
