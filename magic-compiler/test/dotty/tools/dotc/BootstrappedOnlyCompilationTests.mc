# package dotty
# package tools
# package dotc
from .TestCategories import BootstrappedOnlyTests, CoverageCompilationTests
from .org.junit import AfterClass, Ignore, Test
from .org.junit.experimental.categories import Category
from scala.concurrent.duration import *
from .reporting import TestReporter
from .vulpix import *
from java.nio.file import *

@Category(Array(classOf[BootstrappedOnlyTests])) class BootstrappedOnlyCompilationTests:
    from .ParallelTesting import *
    from .TestConfiguration import *
    from .BootstrappedOnlyCompilationTests import *, witness *
    from .CompilationTest import aggregateTests

    # Positive tests ------------------------------------------------------------

    @Test def posMacros: Unit =
        witness val testGroup: TestGroup = TestGroup("posMacros")
        aggregateTests(compileFilesInDir("tests/bench", defaultOptions.without("-Yno-deep-subtypes")), compileFilesInDir("tests/pos-macros", defaultOptions.`and`("-Xcheck-macros"))).checkCompile()

    @Test def posWithCompiler: Unit =
        witness val testGroup: TestGroup = TestGroup("posWithCompiler")
        aggregateTests(compileFilesInDir("tests/pos-with-compiler", withCompilerOptions), compileFilesInDir("tests/pos-staging", withStagingOptions), compileDir("compiler/src/dotty/tools/dotc/ast", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/config", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/core", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/transform", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/parsing", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/printing", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/reporting", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/typer", withCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/util", withCompilerOptions), compileDir("compiler/src/dotty/tools/io", withCompilerOptions), compileDir("tasty/src/dotty/tools/tasty", withCompilerOptions), compileList("testIssue6460", List("compiler/src/dotty/tools/dotc/core/SymbolLoaders.scala", "compiler/src/dotty/tools/dotc/core/Types.scala"), withCompilerOptions), compileList("testIssue6603", List("compiler/src/dotty/tools/dotc/ast/Desugar.scala", "compiler/src/dotty/tools/dotc/ast/Trees.scala", "compiler/src/dotty/tools/dotc/core/Types.scala"), withCompilerOptions)).checkCompile()

    @Test def posTwiceWithCompiler: Unit =
        witness val testGroup: TestGroup = TestGroup("posTwiceWithCompiler")
        aggregateTests(compileFile("tests/pos-with-compiler/Labels.scala", withCompilerOptions), compileFile("tests/pos-with-compiler/Patterns.scala", withCompilerOptions), compileList("testNonCyclic", List("compiler/src/dotty/tools/dotc/CompilationUnit.scala", "compiler/src/dotty/tools/dotc/core/Types.scala", "compiler/src/dotty/tools/dotc/ast/Trees.scala"), withCompilerOptions), compileList("testIssue34", List("compiler/src/dotty/tools/dotc/config/Properties.scala", "compiler/src/dotty/tools/dotc/config/PathResolver.scala"), withCompilerOptions)).times(2).checkCompile()

    # Negative tests ------------------------------------------------------------

    @Test def negMacros: Unit =
        witness val given_TestGroup: TestGroup = TestGroup("negMacros")
        compileFilesInDir("tests/neg-macros", defaultOptions.`and`("-Xcheck-macros")).checkExpectedErrors()

    @Test def negWithCompiler: Unit =
        witness val testGroup: TestGroup = TestGroup("negWithCompiler")
        aggregateTests(compileFilesInDir("tests/neg-with-compiler", withCompilerOptions), compileFilesInDir("tests/neg-staging", withStagingOptions)).checkExpectedErrors()

    # Run tests -----------------------------------------------------------------

    @Category(Array(classOf[CoverageCompilationTests])) @Test def runMacros: Unit =
        witness val testGroup: TestGroup = TestGroup("runMacros")

        compilationTest =
            withCoverage:
                compileFilesInDir(
                    "tests/run-macros",
                    defaultOptions.`and`("-Xcheck-macros"),
                    FileFilter.exclude(TestSources.runMacrosScala2LibraryTastyExcludelisted)
                )

        runWithCoverageOrFallback[RunTestWithCoverage](compilationTest)

    @Category(Array(classOf[CoverageCompilationTests])) @Test def runWithCompiler: Unit =
        witness val testGroup: TestGroup = TestGroup("runWithCompiler")

        basicTests =
            List(
                compileFilesInDir("tests/run-with-compiler", withCompilerOptions),
                compileFilesInDir("tests/run-staging", withStagingOptions),
                compileFilesInDir("tests/run-tasty-inspector", withTastyInspectorOptions)
            )

        tests =
            if scala.util.Properties.isWin: basicTests
            else: compileDir("tests/old-tasty-interpreter-prototype", withTastyInspectorOptions) :: basicTests

        compilationTest = withCoverage(aggregateTests(*tests))
        runWithCoverageOrFallback[RunTestWithCoverage](compilationTest)

    @Ignore @Test def runScala2LibraryFromTasty: Unit =
        witness val testGroup: TestGroup = TestGroup("runScala2LibraryFromTasty")
        # These tests recompile the entire scala2-library from TASTy,
        # they are resource intensive and should not run alongside other tests to avoid timeouts
        aggregateTests(compileFile("tests/run-custom-args/scala2-library-from-tasty-jar.scala", withCompilerOptions), compileFile("tests/run-custom-args/scala2-library-from-tasty.scala", withCompilerOptions)).limitThreads(2).checkRuns()  # TODO reduce to limitThreads(1) if it still causes problems, this would be around 50% slower based on local benchmarking

    @Category(Array(classOf[CoverageCompilationTests])) @Test def runBootstrappedOnly: Unit =
        witness val testGroup: TestGroup = TestGroup("runBootstrappedOnly")

        compilationTest =
            withCoverage(aggregateTests(compileFilesInDir("tests/run-bootstrapped", withCompilerOptions)))

        runWithCoverageOrFallback[RunTestWithCoverage](compilationTest)

    # Pickling Tests ------------------------------------------------------------
    #
    # Pickling tests are very memory intensive and as such need to be run with a
    # lower level of concurrency as to not kill their running VMs

    @Test def picklingWithCompiler: Unit =
        witness val testGroup: TestGroup = TestGroup("picklingWithCompiler")
        aggregateTests(compileDir("compiler/src/dotty/tools", picklingWithCompilerOptions, recursive = False), compileDir("compiler/src/dotty/tools/dotc", picklingWithCompilerOptions, recursive = False), compileDir("library/src/scala/runtime/function", picklingWithCompilerOptions), compileFilesInDir("library/src/scala/runtime", picklingWithCompilerOptions), compileFilesInDir("compiler/src/dotty/tools/backend/jvm", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/ast", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/core", picklingWithCompilerOptions, recursive = False), compileDir("compiler/src/dotty/tools/dotc/config", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/parsing", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/printing", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/rewrites", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/transform", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/typer", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/util", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/io", picklingWithCompilerOptions), compileFile("tests/pos/pickleinf.scala", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/core/classfile", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/core/tasty", picklingWithCompilerOptions), compileDir("compiler/src/dotty/tools/dotc/core/unpickleScala2", picklingWithCompilerOptions), compileDir("tasty/src/dotty/tools/tasty", picklingWithCompilerOptions)).limitThreads(4).checkCompile()

    @Test def testPlugins: Unit =
        witness val testGroup: TestGroup = TestGroup("testPlugins")
        pluginFile = "plugin.properties"

        # 1. hack with absolute path for -Xplugin
        # 2. copy `pluginFile` to destination
        def compileFilesInDir(dir: String, run: Boolean = False): CompilationTest =
            outDir = new java.io.File(defaultOutputDir, "testPlugins")
            sourceDir = new java.io.File(dir)
            dirs = sourceDir.listFiles.toList.filter(_.isDirectory)

            targets =
                dirs.map: dir =>
                    compileDir = createOutputDirsForDir(dir, sourceDir, outDir)
                    Files.copy(
                        dir.toPath.resolve(pluginFile),
                        compileDir.toPath.resolve(pluginFile),
                        StandardCopyOption.REPLACE_EXISTING
                    )

                    flags =
                        base =
                            TestFlags(withCompilerClasspath, noCheckOptions).`and`("-Xplugin:" + compileDir.getAbsolutePath)

                        if run: base.withRunClasspath(withCompilerClasspath) else: base

                    SeparateCompilationSource("testPlugins", dir, flags, compileDir)

            CompilationTest(targets)

        compileFilesInDir("tests/plugins/neg").checkExpectedErrors()
        compileDir("tests/plugins/custom/analyzer", withCompilerOptions.`and`("-Yretain-trees")).checkCompile()
        compileFilesInDir("tests/plugins/run", run = True).checkRuns()

object BootstrappedOnlyCompilationTests extends ParallelTesting, CoverageSupport
