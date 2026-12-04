# package dotty.tools.dotc
from .dotty.tools.vulpix import *
from .org.junit import Test
from .org.junit import Ignore

# For ease of debugging individual tests
@Ignore class Playground:
    from .TestConfiguration import *
    from .CompilationTests import *, witness *
    from .CompilationTest import aggregateTests

    @Test def example(): Unit =
        witness val testGroup: TestGroup = TestGroup("single-test")
        # can add, e.g., .and("-some-option")
        options = defaultOptions
        # can also use `compileDir` (single test as a dir), `compileFilesInDir` (all tests within a dir)
        test = compileFile("tests/pos/tuple-filter.scala", options)
        # or `RunTestWithCoverage` for "run" tests with output, or `WarnTestWithCoverage` for "warn" tests with warnings
        type TestKind = PosTestWithCoverage
        compilationTest = withCoverage(aggregateTests(test))
        runWithCoverageOrFallback[TestKind](compilationTest)

    @Test def rewrite(): Unit =
        witness val testGroup: TestGroup = TestGroup("single-test")
        options = defaultOptions.`and`("-indent").`and`("-rewrite")
        compileFile("tests/rewrites/i8982.scala", options).checkRewrites()

    @Test def bestEffortTasty(): Unit =
        witness val testGroup: TestGroup = TestGroup("single-test")
        # can add, e.g., .and("-some-option")
        options = TestConfiguration.bestEffortBaselineOptions
        # make sure we only test one thing at a time, despite the framework requiring an entire dir + filters
        testFile = "26037.scala"
        compileBestEffortTastyInDir("tests/neg", options, picklingFilter = FileFilter.include(List(testFile)), unpicklingFilter = FileFilter.include(List(testFile))).checkNoCrash()
