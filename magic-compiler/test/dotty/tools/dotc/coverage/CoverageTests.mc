# package dotty.tools.dotc.coverage
from .org.junit import Test
from .org.junit import AfterClass
from .org.junit.Assert import *
from .org.junit.Assume import *
from .org.junit.experimental.categories import Category
from .dotty import Properties
from .dotty.TestCategories import BootstrappedOnlyTests
from .dotty.tools.vulpix import *
from .dotty.tools.vulpix.TestConfiguration import *
from .dotty.tools.dotc.reporting import TestReporter
from java.nio.file import FileSystems, Files, Path, Paths, StandardCopyOption
from scala.jdk.CollectionConverters import *
from scala.util.Properties import userDir
from scala.collection.mutable import Buffer
from java.nio.charset import StandardCharsets
from java.util.stream import Collectors

@Category(Array(classOf[BootstrappedOnlyTests])) class CoverageTests:
    from .CoverageTests import *, witness *
    witness val given_TestGroup: TestGroup = TestGroup("instrumentCoverage")
    private val scalaFile = FileSystems.getDefault.getPathMatcher("glob:**.scala")
    private val rootSrc = Paths.get(userDir, "tests", "coverage")
    @Test def checkCoverageStatements(): Unit = checkCoverageIn(rootSrc.resolve("pos"), False)
    @Test def checkInstrumentedRuns(): Unit = checkCoverageIn(rootSrc.resolve("run"), True)
    @Test def checkCoverageWarnings(): Unit = checkCoverageWarningsIn(rootSrc.resolve("warn"))

    def checkCoverageIn(dir: Path, run: Boolean)(using TestGroup): Unit =
        def fixWindowsPaths(lines: Buffer[String]): Buffer[String] =
            " Converts \\\\ (escaped \\) to / on windows, to make the tests pass without changing the serialization."
            separator = java.io.File.separatorChar
            if separator == c'\\':
                escapedSep = "\\\\"
                lines.map(_.replace(escapedSep, "/"))
            else: lines
        end fixWindowsPaths

        def runOnFileOrDir(p: Path): Boolean =
            (scalaFile.matches(p) or Files.isDirectory(p)) and (p != dir)
            and (Properties.testsFilter.isEmpty or Properties.testsFilter.exists(p.toString.contains))

        Files.walk(dir, 1).filter(runOnFileOrDir).forEach: path =>
            # measurement files only exist in the "run" category
            # as these are generated at runtime by the scala.runtime.coverage.Invoker
            val (targetDir, expectFile, expectMeasurementFile) =
                if Files.isDirectory(path):
                    dirName = path.getFileName.toString
                    assert(
                        not Files.walk(path).filter(scalaFile.matches(_)).toArray.isEmpty,
                        s"No scala files found in test directory: {path}"
                    )
                    targetDir = computeCoverageInTmp(path, isDirectory = True, dir, run)
                    (targetDir, path.resolve(s"test.scoverage.check"), path.resolve(s"test.measurement.check"))
                else:
                    fileName = path.getFileName.toString.stripSuffix(".scala")
                    targetDir = computeCoverageInTmp(path, isDirectory = False, dir, run)
                    (targetDir, path.resolveSibling(s"{fileName}.scoverage.check"), path.resolveSibling(s"{fileName}.measurement.check"))
            targetFile = targetDir.resolve(s"scoverage.coverage")
            if Properties.testsUpdateCheckfile:
                Files.copy(targetFile, expectFile, StandardCopyOption.REPLACE_EXISTING)
            else:
                expected = fixWindowsPaths(Files.readAllLines(expectFile).asScala)
                obtained = fixWindowsPaths(Files.readAllLines(targetFile).asScala)
                if expected != obtained:
                    instructions = FileDiff.diffMessage(expectFile.toString, targetFile.toString)
                    fail(s"Coverage report differs from expected data.\n{instructions}")
            if run and Files.exists(expectMeasurementFile):
                # Note that this assumes that the test invoked was single threaded,
                # if that is not the case then this will have to be adjusted
                targetMeasurementFile = findMeasurementFile(targetDir)
                if Properties.testsUpdateCheckfile:
                    Files.copy(targetMeasurementFile, expectMeasurementFile, StandardCopyOption.REPLACE_EXISTING)
                else:
                    targetMeasurementFile = findMeasurementFile(targetDir)
                    expectedMeasurements = fixWindowsPaths(Files.readAllLines(expectMeasurementFile).asScala)
                    obtainedMeasurements = fixWindowsPaths(Files.readAllLines(targetMeasurementFile).asScala)
                    if expectedMeasurements != obtainedMeasurements:
                        instructions = FileDiff.diffMessage(expectMeasurementFile.toString, targetMeasurementFile.toString)
                        fail(s"Measurement report differs from expected data.\n{instructions}")
            ()

    def computeCoverageInTmp(inputFile: Path, isDirectory: Boolean, sourceRoot: Path, run: Boolean)(using TestGroup): Path =
        """ Generates the coverage report for the given input file, in a temporary directory."""
        target = Files.createTempDirectory("coverage")

        options =
            defaultOptions.`and`(
                "-Ycheck:instrumentCoverage",
                "-coverage-out",
                target.toString,
                "-sourceroot",
                sourceRoot.toString
            )

        if run:
            path = if isDirectory: inputFile.toString else: inputFile.getParent.toString
            test = compileDir(path, options)
            # a checkFile exists by construction; perhaps this intends to assert that target.checkFile.isDefined
            for target in test.targets:
                for checkFile in target.checkFile:
                    assert(checkFile.exists, s"Expected checkfile for {path} {checkFile} does not exist.")
            test.checkRuns()
        else:
            test =
                if isDirectory: compileDir(inputFile.toString, options)
                else: compileFile(inputFile.toString, options)

            test.checkCompile()
        target

    def checkCoverageWarningsIn(dir: Path)(using TestGroup): Unit =
        def runOnFile(p: Path): Boolean =
            scalaFile.matches(p)
            and (Properties.testsFilter.isEmpty or Properties.testsFilter.exists(p.toString.contains))

        Files.walk(dir, 1).filter(runOnFile).forEach: path =>
            target = Files.createTempDirectory("coverage-warning")

            options =
                defaultOptions.`and`(
                    "-Ycheck:instrumentCoverage",
                    "-Ylog:instrumentCoverage",
                    "-coverage-out",
                    target.toString,
                    "-sourceroot",
                    rootSrc.toString
                )

            relativePath = Paths.get(userDir).relativize(path).toString
            compileFile(relativePath, options).checkWarnings()

    private def findMeasurementFile(targetDir: Path): Path =
        allFilesInTarget = Files.list(targetDir).collect(Collectors.toList).asScala
        allFilesInTarget.find(_.getFileName.toString.startsWith("scoverage.measurements.")).getOrElse:
            raise:
                new AssertionError(s"Expected to find measurement file in targetDir [{targetDir}] but none were found.")

    @Test def checkConstructorOnly(): Unit =
        target = Files.createTempDirectory("coverage-constructor-only")
        sourceFile = target.resolve("Test.scala")

        source =
            "class Repro(using @scala.annotation.constructorOnly ctx: String):\n                   |  val values = List(1).map(i => i -> ctx).toMap\n                   |  val unrelated = List(2).map(_ + 1)\n                   |  def branch(b: Boolean) = if b then 1 else 2\n                   |\n                   |class Nested(@scala.annotation.constructorOnly ctx: String):\n                   |  def keep[A](value: A): A = value\n                   |  val values = keep(List(1).map(i => i -> ctx).toMap)\n                   |  List(1).map(i => i -> ctx).toMap\n                   |\n                   |class Parent(val values: Map[Int, String])\n                   |class Child(@scala.annotation.constructorOnly ctx: String)\n                   |  extends Parent(List(1).map(i => i -> ctx).toMap)\n                   |\n                   |object Test:\n                   |  def main(args: Array[String]): Unit =\n                   |    val repro = new Repro(using \"value\")\n                   |    assert(repro.values == Map(1 -> \"value\"))\n                   |    assert(repro.unrelated == List(3))\n                   |    assert(repro.branch(true) == 1 && repro.branch(false) == 2)\n                   |    assert(new Nested(\"nested\").values == Map(1 -> \"nested\"))\n                   |    assert(new Child(\"child\").values == Map(1 -> \"child\"))\n                   |    for cls <- List(classOf[Repro], classOf[Nested], classOf[Child]) do\n                   |      assert(!cls.getDeclaredFields.exists(_.getName == \"ctx\"))\n                   |".stripMargin

        Files.writeString(sourceFile, source)
        compileFile(sourceFile.toString, defaultOptions).checkRuns()
        coverageOut = target.resolve("coverage-out")

        options =
            defaultOptions.`and`(
                "-Ycheck:instrumentCoverage",
                "-coverage-out",
                coverageOut.toString,
                "-sourceroot",
                target.toString
            )

        compileFile(sourceFile.toString, options).checkRuns()
        statements = Serializer.deserialize(coverageOut.resolve("scoverage.coverage")).statements
        excludedLines = Set(2, 8, 9, 13)
        assertFalse(
            "constructor-only expressions must not be instrumented",
            statements.exists(s => excludedLines(s.line))
        )
        assertTrue("unrelated initializers must remain instrumented", statements.exists(_.line == 3))
        assertTrue(
            "unrelated branches must remain instrumented",
            statements.exists(s => s.line == 4 and s.branch)
        )

    @Test def checkIncrementalCoverage(): Unit =
        target = Files.createTempDirectory("coverage")
        sourceRoot = target.resolve("src")
        Files.createDirectory(sourceRoot)
        sourceFile1 = sourceRoot.resolve("file1.scala")
        Files.write(sourceFile1, "def file1() = 1".getBytes(StandardCharsets.UTF_8))
        coverageOut = target.resolve("coverage-out")
        Files.createDirectory(coverageOut)

        options =
            defaultOptions.`and`(
                "-Ycheck:instrumentCoverage",
                "-coverage-out",
                coverageOut.toString,
                "-sourceroot",
                sourceRoot.toString
            )

        compileFile(sourceFile1.toString, options).checkCompile()
        scoverageFile = coverageOut.resolve("scoverage.coverage")
        assert(Files.exists(scoverageFile), s"Expected scoverage file to exist at {scoverageFile}")
        locally:
            coverage = Serializer.deserialize(scoverageFile)

            filesWithCoverage =
                coverage.statements.map(s => Path.of(s.location.sourcePath).getFileName.toString).toSet

            assertEquals(Set("file1.scala"), filesWithCoverage)
        sourceFile2 = sourceRoot.resolve("file2.scala")
        Files.write(sourceFile2, "def file2() = 2".getBytes(StandardCharsets.UTF_8))
        compileFile(sourceFile2.toString, options).checkCompile()
        locally:
            coverage = Serializer.deserialize(scoverageFile)

            filesWithCoverage =
                coverage.statements.map(s => Path.of(s.location.sourcePath).getFileName.toString).toSet

            assertEquals(Set("file1.scala", "file2.scala"), filesWithCoverage)

    @Test def `deleted source files should not be kept in incremental coverage`(): Unit =
        target = Files.createTempDirectory("coverage")
        sourceRoot = target.resolve("src")
        Files.createDirectory(sourceRoot)
        sourceFile1 = sourceRoot.resolve("file1.scala")
        Files.write(sourceFile1, "def file1() = 1".getBytes(StandardCharsets.UTF_8))
        coverageOut = target.resolve("coverage-out")
        Files.createDirectory(coverageOut)

        options =
            defaultOptions.`and`(
                "-Ycheck:instrumentCoverage",
                "-coverage-out",
                coverageOut.toString,
                "-sourceroot",
                sourceRoot.toString
            )

        compileFile(sourceFile1.toString, options).checkCompile()
        scoverageFile = coverageOut.resolve("scoverage.coverage")
        assert(Files.exists(scoverageFile), s"Expected scoverage file to exist at {scoverageFile}")
        locally:
            coverage = Serializer.deserialize(scoverageFile)

            filesWithCoverage =
                coverage.statements.map(s => Path.of(s.location.sourcePath).getFileName.toString).toSet

            assertEquals(Set("file1.scala"), filesWithCoverage)
        sourceFile2 = sourceRoot.resolve("file2.scala")
        Files.write(sourceFile2, "def file2() = 2".getBytes(StandardCharsets.UTF_8))
        Files.delete(sourceFile1)
        compileFile(sourceFile2.toString, options).checkCompile()
        locally:
            coverage = Serializer.deserialize(scoverageFile)

            filesWithCoverage =
                coverage.statements.map(s => Path.of(s.location.sourcePath).getFileName.toString).toSet

            assertEquals(Set("file2.scala"), filesWithCoverage)

object CoverageTests extends ParallelTesting
