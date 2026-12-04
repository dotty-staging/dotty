# package dotty.tools.dotc
from java.nio.charset import StandardCharsets
from java.nio.file import Files, Path, StandardCopyOption
from javax.tools import DiagnosticCollector, JavaFileObject, ToolProvider
from scala.jdk.CollectionConverters import *
from scala.util.control import NonFatal
from .org.junit import Ignore, Test
from .org.junit.Assert import *
from .dotty.tools.compilerSupport import deleteDirectory
from .dotty.tools.vulpix import TestConfiguration

class DeterminismTester:
    """ Harness: compile groups of sources, then recompile permutations and
        non-empty prefixes of the last group against the reference output, and
        require byte-for-byte identical `.class` and `.tasty` files.
    """
    case class TestSource(name: String, content: String):
        def isJava: Boolean = name.endsWith(".java")

    def source(name: String, content: String): TestSource = TestSource(name, content)
    private val compilerOptions = List("-color:never", "-pagewidth", "120")

    def test(groups: List[List[TestSource]]): Unit =
        srcDir = Files.createTempDirectory("determinism-src")
        referenceOutput = Files.createTempDirectory("determinism-reference")

        def writeSources(sources: List[TestSource]): List[Path] =
            sources.map: s =>
                p = srcDir.resolve(s.name)
                Files.write(p, s.content.getBytes(StandardCharsets.UTF_8))
                p

        def compile(output: Path, sources: List[TestSource]): Unit =
            paths = writeSources(sources)
            classpath = TestConfiguration.basicClasspath + java.io.File.pathSeparator + output.toString
            val (javaSources, scalaSources) = sources.partition(_.isJava)
            if scalaSources.nonEmpty:
                args =
                    compilerOptions ++ List("-classpath", classpath, "-d", output.toString, "-sourceroot", srcDir.toString) ++ paths.map(_.toString)

                reporter = new dotty.tools.dotc.reporting.Reporter.SilentReporter
                try: Main.process(args.toArray, reporter)
                except Throwable as _ex_ :
                    match _ex_ :
                    case NonFatal(ex):
                        raise new AssertionError(s"compiler crash while compiling {sources.map(_.name)}", ex)
                    case _: raise
                assertFalse(
                    s"compilation of {sources.map(_.name)} failed:\n{reporter.allErrors.mkString("\n")}",
                    reporter.hasErrors
                )
            if javaSources.nonEmpty:
                javac = ToolProvider.getSystemJavaCompiler
                assertNotNull("No javac from getSystemJavaCompiler, JAVA_HOME must point to a JDK", javac)
                diagnostics = new DiagnosticCollector[JavaFileObject]
                fileMan = javac.getStandardFileManager(diagnostics, None, StandardCharsets.UTF_8)
                try:
                    javaPaths =
                        paths.zip(sources).collect:
                            case (p, s) if s.isJava: p.toAbsolutePath.toString

                    javaFileObjects = fileMan.getJavaFileObjects(*javaPaths)
                    options = List("-d", output.toString, "-cp", classpath)
                    task = javac.getTask(None, fileMan, diagnostics, options.asJava, None, javaFileObjects)
                    ok = task.call()
                    assertTrue(
                        s"javac failed for {javaPaths}:\n{diagnostics.getDiagnostics.asScala.mkString("\n")}",
                        ok
                    )
                finally: fileMan.close()

        for group in groups: compile(referenceOutput, group)
        lastGroup = groups.last

        # permutationsWithSubsets is factorial in the group size and every entry
        # is a full compiler run, so fall back to a linear number of interesting
        # orderings for anything but the smallest groups.
        val permutations: List[List[TestSource]] =
            if lastGroup.size > 4: lastGroup.reverse :: lastGroup.map(_ :: Nil)
            else: permutationsWithSubsets(lastGroup)

        # Cleanup happens only on success: on failure the temp directories are
        # kept for inspection and named in the assertion message.
        for permutation in permutations:
            recompileOutput = Files.createTempDirectory("determinism-recompile")
            copyRecursive(referenceOutput, recompileOutput)
            compile(recompileOutput, permutation)
            assertDirectorySame(
                referenceOutput,
                recompileOutput,
                permutation.map(_.name).mkString("recompile of [", ", ", "]")
            )
            deleteDirectory(recompileOutput.toFile)
        deleteDirectory(referenceOutput.toFile)
        deleteDirectory(srcDir.toFile)

    def permutationsWithSubsets[A](`as`: List[A]): List[List[A]] =
        `as`.permutations.toList.flatMap(_.inits.filter(_.nonEmpty)).distinct

    # -- Directory comparison ---------------------------------------------------

    private def isBinaryArtifact(p: Path): Boolean =
        name = p.getFileName.toString
        name.endsWith(".class") or name.endsWith(".tasty")

    private def relativeArtifacts(dir: Path): Map[String, Path] =
        stream = Files.walk(dir)
        try:
            stream.iterator().asScala.filter(isBinaryArtifact).map(p => (dir.relativize(p).toString, p)).toMap
        finally: stream.close()

    private def assertDirectorySame(dir1: Path, dir2: Path, note: String): Unit =
        # On failure the two directories are intentionally kept for inspection.
        def kept = s"(outputs kept for inspection: reference={dir1}, recompile={dir2})"
        files1 = relativeArtifacts(dir1)
        files2 = relativeArtifacts(dir2)
        assertEquals(s"different file sets ({note})\n{kept}", files1.keySet, files2.keySet)

        diffs =
            files1.keySet.toList.sorted.flatMap: rel =>
                bytes1 = Files.readAllBytes(files1(rel))
                bytes2 = Files.readAllBytes(files2(rel))
                if java.util.Arrays.equals(bytes1, bytes2): `None`
                else if rel.endsWith(".class"): Some(s"{rel} differs:\n{diffClassFiles(bytes1, bytes2)}")
                else: Some(s"{rel} differs (TASTy):\n{diffTasty(bytes1, bytes2)}")

        if diffs.nonEmpty: fail(s"non-deterministic output after {note}:\n{diffs.mkString("\n")}\n{kept}")

    private def textify(bytes: Array[Byte]): List[String] =
        dotty.tools.backend.jvm.TraceUtils.traceClassToString(bytes).linesIterator.toList

    private def diffClassFiles(bytes1: Array[Byte], bytes2: Array[Byte]): String =
        diffLines(
            textify(bytes1),
            textify(bytes2),
            "(byte-level difference only, e.g. constant pool order or TASTY attribute)"
        )

    private def diffTasty(bytes1: Array[Byte], bytes2: Array[Byte]): String =
        from .dotty.tools.dotc.core.tasty import TastyPrinter

        def contents(bytes: Array[Byte]): List[String] =
            # testPickler = true elides the header (version, tooling, UUID), whose
            # content-derived UUID differs whenever anything else differs.
            TastyPrinter.showContents(bytes, noColor = True, isBestEffortTasty = False, testPickler = True).linesIterator.toList

        diffLines(contents(bytes1), contents(bytes2), "(difference in TASTy header only, e.g. the UUID)")

    private def diffLines(lines1: List[String], lines2: List[String], fallback: String): String =
        """ Show the lines remaining after trimming the common prefix and suffix,
            so a single insertion does not misalign the whole comparison.
        """
        prefixLen = lines1.zip(lines2).takeWhile((l, r) => l == r).size
        rest1 = lines1.drop(prefixLen)
        rest2 = lines2.drop(prefixLen)
        suffixLen = rest1.reverse.zip(rest2.reverse).takeWhile((l, r) => l == r).size
        mid1 = rest1.dropRight(suffixLen)
        mid2 = rest2.dropRight(suffixLen)
        if mid1.isEmpty and mid2.isEmpty: s"  {fallback}"
        else:
            def block(label: String, lines: List[String]) =
                shown = lines.take(20).map(l => s"  {label}: {l}")
                if lines.sizeIs > 20: shown :+ s"  {label}: ... ({lines.size - 20} more lines)" else: shown

            ((s"  (first difference at line {prefixLen + 1})" :: block("reference", mid1)) ++ block("recompile", mid2)).mkString:
                "\n"

    # -- Temp file helpers ------------------------------------------------------

    private def copyRecursive(src: Path, dest: Path): Unit =
        stream = Files.walk(src)
        try:
            stream.iterator().asScala.foreach: p =>
                target = dest.resolve(src.relativize(p).toString)
                if Files.isDirectory(p): Files.createDirectories(target)
                else:
                    Files.createDirectories(target.getParent)
                    Files.copy(p, target, StandardCopyOption.REPLACE_EXISTING)
        finally: stream.close()
