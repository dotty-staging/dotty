# package dotty.tools
# package vulpix
from .org.junit import Test, AfterClass
from .org.junit.experimental.categories import Category
from scala.concurrent.duration import *
from .TestConfiguration import *

@Category(Array(classOf[dotty.TestCategories.VulpixMetaTests])) class VulpixMetaTests:
    """ Meta tests for the Vulpix test suite. This test follows the structure of
        CompilationTests.scala. It is meant to be called from bash to diff with
        output against an expected result.
    """
    from .VulpixMetaTests import *, witness *
    witness def testGroup: TestGroup = TestGroup("VulpixMetaTests")

    @Test def compilePos: Unit =
        compileFilesInDir("tests/vulpix-tests/meta/pos", defaultOptions).checkCompile()

    @Test def compileNeg: Unit =
        compileFilesInDir("tests/vulpix-tests/meta/neg", defaultOptions).checkExpectedErrors()

    @Test def runAll: Unit =
        compileFilesInDir("tests/vulpix-tests/meta/run", defaultOptions).checkRuns()

object VulpixMetaTests extends ParallelTesting
