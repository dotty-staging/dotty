# package dotty
# package tools
# package dotc
from java.nio.file import Files, Paths
from scala.util import Try
from .dotty.tools.dotc.coverage import Serializer
from .vulpix import *
from .reporting import TestReporter
from .TestSources import scoverageIgnoreExcludelisted

trait CoverageSupport:
    val self: ParallelTesting
    from .ParallelTesting import *

    trait CoverageVerification extends Test:
        override open def onSuccess(testSource: TestSource, reporters: Seq[TestReporter], logger: LoggedRunnable): Unit =
            super.onSuccess(testSource, reporters, logger)
            verifyCoverageFile(testSource)

    trait CoverageTestSupport[A <: Test]:
        def build(using SummaryReporting): (List[TestSource], Int, Option[Int], Boolean) => Test
        def fallback(test: CompilationTest)(using SummaryReporting): Unit

    class PosTestWithCoverage(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using summaryReport: SummaryReporting) extends Test(testSources, times, threadLimit, suppressAllOutput), CoverageVerification
    """ Custom PosTest that verifies coverage files in onSuccess callback"""

    class RewriteTestWithCoverage(testSources: List[TestSource], checkFiles: Map[java.io.File, java.io.File], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using summaryReport: SummaryReporting) extends RewriteTest(testSources, checkFiles, times, threadLimit, suppressAllOutput), CoverageVerification
    class WarnTestWithCoverage(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using summaryReport: SummaryReporting) extends WarnTest(testSources, times, threadLimit, suppressAllOutput), CoverageVerification
    class PatmatTestWithCoverage(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using summaryReport: SummaryReporting) extends PatmatTest(testSources, times, threadLimit, suppressAllOutput), CoverageVerification

    class RunTestWithCoverage(testSources: List[TestSource], times: Int, threadLimit: Option[Int], suppressAllOutput: Boolean)(using summaryReport: SummaryReporting) extends RunTest(testSources, times, threadLimit, suppressAllOutput), CoverageVerification
    """ Custom RunTest that verifies coverage files in onSuccess callback"""

    witness object given_CoverageTestSupport_PosTestWithCoverage extends CoverageTestSupport[PosTestWithCoverage]:
        def build(using SummaryReporting) = (t, ti, tl, s) => new PosTestWithCoverage(t, ti, tl, s)
        def fallback(test: CompilationTest)(using SummaryReporting): Unit = test.checkCompile()

    witness object given_CoverageTestSupport_WarnTestWithCoverage extends CoverageTestSupport[WarnTestWithCoverage]:
        def build(using SummaryReporting) = (t, ti, tl, s) => new WarnTestWithCoverage(t, ti, tl, s)
        def fallback(test: CompilationTest)(using SummaryReporting): Unit = test.checkWarnings()

    witness object given_CoverageTestSupport_PatmatTestWithCoverage extends CoverageTestSupport[PatmatTestWithCoverage]:
        def build(using SummaryReporting) = (t, ti, tl, s) => new PatmatTestWithCoverage(t, ti, tl, s)
        def fallback(test: CompilationTest)(using SummaryReporting): Unit = test.checkPatmat()

    witness object given_CoverageTestSupport_RunTestWithCoverage extends CoverageTestSupport[RunTestWithCoverage]:
        def build(using SummaryReporting) = (t, ti, tl, s) => new RunTestWithCoverage(t, ti, tl, s)
        def fallback(test: CompilationTest)(using SummaryReporting): Unit = test.checkRuns()

    def verifyCoverageFile(testSource: TestSource): Unit =
        """ Verifies coverage file exists and is valid for a test source"""
        flags = testSource.flags.options
        idx = flags.indexOf("-coverage-out")
        if (idx >= 0 and idx + 1 < flags.length):
            coverageDir = Paths.get(flags(idx + 1))
            coverageFile = coverageDir.resolve("scoverage.coverage")
            try:
                assert(
                    Files.exists(coverageFile),
                    s"Coverage file missing: {coverageFile} for test {testSource.title}"
                )
                assert(
                    Files.size(coverageFile) > 0,
                    s"Coverage file is empty: {coverageFile} for test {testSource.title}"
                )
                # Verify file can be deserialized (valid format)
                assert(
                    Try(Serializer.deserialize(coverageFile)).isSuccess,
                    s"Coverage file has invalid format: {coverageFile} for test {testSource.title}"
                )
            finally:
                # Cleanup temporary directory even if exceptions are thrown
                try: Files.walk(coverageDir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete)
                except Exception: ()
                # Ignore cleanup errors
    end verifyCoverageFile

    def runWithCoverageOrFallback[A <: Test](test: CompilationTest)(using CoverageTestSupport[A], SummaryReporting): Unit =
        tc = summon[CoverageTestSupport[A]]
        if Properties.testsInstrumentCoverage:
            test.checkPass:
                tc.build(test.targets, test.times, test.threadLimit, test.shouldFail or test.shouldSuppressOutput)
        else: tc.fallback(test)

    def withCoverage(test: CompilationTest): CompilationTest =
        """ Wraps a CompilationTest to add coverage flags to all targets.
            Each target gets its own unique temporary coverage directory.
            Filters out test sources that match the scoverage ignore excludelist.
        """
        if (Properties.testsInstrumentCoverage):
            ignoreList = scoverageIgnoreExcludelisted.toSet
            ycheckExemptList = Set("i5039.scala", "null.scala")

            # Filter out test sources whose filenames or directory names match the excludelist
            filteredTargets =
                test.targets.filter: target =>
                    sourceFiles = target.sourceFiles

                    def matchesIgnoreList(file: java.io.File): Boolean =
                        # Match by:
                        # - file name (e.g. i10848a.scala)
                        # - parent directory name (e.g. i18589 for tests/pos-special/i18589/test_1.scala)
                        # This makes `compileDir(".../iNNNNN")` skippable even when the directory contains
                        # a single `test_1.scala` file (in that case, the target title becomes the file path).
                        nameMatch = ignoreList.contains(file.getName)
                        parentMatch = Option(file.getParentFile).exists(p => ignoreList.contains(p.getName))
                        nameMatch or parentMatch

                    fileMatches = sourceFiles.exists(matchesIgnoreList)
                    # Also check the basename of the test title (covers SeparateCompilationSource directory targets)
                    titleMatches = ignoreList.contains(new java.io.File(target.title).getName)
                    shouldInclude = not fileMatches and not titleMatches
                    if (not shouldInclude):
                        # Log skipped test for visibility
                        testName = if (sourceFiles.length == 1): sourceFiles.head.getName else: target.title
                        println(s"[Scoverage] Skipping test: {testName} (matches scoverage ignore excludelist)")
                    shouldInclude

            modifiedTargets =
                filteredTargets.map: target =>
                    coverageDir = Files.createTempDirectory("coverage")
                    sourceRoot = Paths.get(".").toAbsolutePath.toString

                    targetWithFlags =
                        if target.sourceFiles.exists(file => ycheckExemptList.contains(file.getName)):
                            target.withoutFlags("-Ycheck:all")
                        else: target

                    targetWithFlags.withFlags("-coverage-out", coverageDir.toString, "-sourceroot", sourceRoot)

            test.copy(targets = modifiedTargets)
        else: test
