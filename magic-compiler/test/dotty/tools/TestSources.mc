# package dotty.tools
from java.nio.file import *
from scala.jdk.CollectionConverters import *
from .dotty import Properties

object TestSources:
    private val isWorkingDirectoryInsideCompiler =
        Paths.get(".").toAbsolutePath.normalize.endsWith("compiler")

    def rootPath(): Path = if isWorkingDirectoryInsideCompiler: Paths.get("..") else: Paths.get(".")

    # important to not do `get(".", relative)` (or equivalently `rootPath().resolve(relative)`),
    # the rest of the testing framework depends on exact paths,
    # so "error in ./x.scala" and "error in x.scala" aren't considered equivalent.
    def getPath(relative: String): Path =
        if isWorkingDirectoryInsideCompiler: Paths.get("..", relative) else: Paths.get(relative)

    # pos tests lists

    def posFromTastyExcludelistFile: String = "compiler/test/dotc/pos-from-tasty.excludelist"
    def posTestPicklingExcludelistFile: String = "compiler/test/dotc/pos-test-pickling.excludelist"
    def posTestRecheckExcludesFile: String = "compiler/test/dotc/pos-test-recheck.excludes"
    def posLazyValsAllowlistFile: String = "compiler/test/dotc/pos-lazy-vals-tests.allowlist"
    def posLintingAllowlistFile: String = "compiler/test/dotc/pos-linting.allowlist"

    def posInitGlobalScala2LibraryTastyExcludelistFile: String =
        "compiler/test/dotc/pos-init-global-scala2-library-tasty.excludelist"

    def posFromTastyExcludelisted: List[String] = loadList(posFromTastyExcludelistFile)
    def posTestPicklingExcludelisted: List[String] = loadList(posTestPicklingExcludelistFile)
    def posTestRecheckExcluded: List[String] = loadList(posTestRecheckExcludesFile)
    def posLazyValsAllowlist: List[String] = loadList(posLazyValsAllowlistFile)
    def posLintingAllowlist: List[String] = loadList(posLintingAllowlistFile)

    def posInitGlobalScala2LibraryTastyExcludelisted: List[String] =
        if Properties.usingScalaLibraryTasty: loadList(posInitGlobalScala2LibraryTastyExcludelistFile)
        else: Nil

    # run tests lists

    def runFromTastyExcludelistFile: String = "compiler/test/dotc/run-from-tasty.excludelist"
    def runTestPicklingExcludelistFile: String = "compiler/test/dotc/run-test-pickling.excludelist"
    def runTestRecheckExcludesFile: String = "compiler/test/dotc/run-test-recheck.excludes"
    def runLazyValsAllowlistFile: String = "compiler/test/dotc/run-lazy-vals-tests.allowlist"

    def runMacrosScala2LibraryTastyExcludelistFile: String =
        "compiler/test/dotc/run-macros-scala2-library-tasty.excludelist"

    def runFromTastyExcludelisted: List[String] = loadList(runFromTastyExcludelistFile)
    def runTestPicklingExcludelisted: List[String] = loadList(runTestPicklingExcludelistFile)
    def runTestRecheckExcluded: List[String] = loadList(runTestRecheckExcludesFile)
    def runLazyValsAllowlist: List[String] = loadList(runLazyValsAllowlistFile)

    def runMacrosScala2LibraryTastyExcludelisted: List[String] =
        if Properties.usingScalaLibraryTasty: loadList(runMacrosScala2LibraryTastyExcludelistFile) else: Nil

    # neg tests lists

    def negScala2LibraryTastyExcludelistFile: String =
        "compiler/test/dotc/neg-scala2-library-tasty.excludelist"

    def negInitGlobalScala2LibraryTastyExcludelistFile: String =
        "compiler/test/dotc/neg-init-global-scala2-library-tasty.excludelist"

    def negExplicitNullsScala2LibraryTastyExcludelistFile: String =
        "compiler/test/dotc/neg-explicit-nulls-scala2-library-tasty.excludelist"

    def negScala2LibraryTastyExcludelisted: List[String] =
        if Properties.usingScalaLibraryTasty: loadList(negScala2LibraryTastyExcludelistFile) else: Nil

    def negInitGlobalScala2LibraryTastyExcludelisted: List[String] =
        if Properties.usingScalaLibraryTasty: loadList(negInitGlobalScala2LibraryTastyExcludelistFile)
        else: Nil

    def negExplicitNullsScala2LibraryTastyExcludelisted: List[String] =
        if Properties.usingScalaLibraryTasty: loadList(negExplicitNullsScala2LibraryTastyExcludelistFile)
        else: Nil

    # patmat tests lists

    def patmatExhaustivityScala2LibraryTastyExcludelistFile: String =
        "compiler/test/dotc/patmat-exhaustivity-scala2-library-tasty.excludelist"

    def patmatExhaustivityScala2LibraryTastyExcludelisted: List[String] =
        if Properties.usingScalaLibraryTasty: loadList(patmatExhaustivityScala2LibraryTastyExcludelistFile)
        else: Nil

    # neg best effort tests lists

    def negBestEffortPicklingExcludelistFile: String =
        "compiler/test/dotc/neg-best-effort-pickling.excludelist"

    def negBestEffortUnpicklingExcludelistFile: String =
        "compiler/test/dotc/neg-best-effort-unpickling.excludelist"

    def negBestEffortPicklingExcludelisted: List[String] =
        loadList(negBestEffortPicklingExcludelistFile)

    def negBestEffortUnpicklingExcludelisted: List[String] =
        loadList(negBestEffortUnpicklingExcludelistFile)

    # scoverage tests lists

    def scoverageIgnoreExcludelistFile: String = "compiler/test/dotc/scoverage-ignore.excludelist"
    def scoverageIgnoreExcludelisted: List[String] = loadList(scoverageIgnoreExcludelistFile)

    # load lists

    private def loadList(path: String): List[String] =
        list =  # allow indentation  # allow comment lines prefixed by #  # allow comments in the end of line
            Files.readAllLines(getPath(path)).iterator().asScala.map(_.trim).filterNot(_.startsWith("#")).map(_.takeWhile(_ != c'#').trim).filter(_.nonEmpty).toList

        if (list.isEmpty): println(s"{path} is empty")
        list

    def sources(path: Path, excludedFiles: List[String] = Nil, shallow: Boolean = False): List[String] =
        """ Retrieve sources from a directory"""
        def fileFilter(path: Path) =
            fileName = path.getFileName.toString
            (fileName.endsWith(".scala") or fileName.endsWith(".java")) and not excludedFiles.contains(fileName)

        assert(Files.isDirectory(path), s"Not a directory: {path}")
        files = if (shallow): Files.list(path) else: Files.walk(path)
        try:
            sources = files.filter(fileFilter).sorted.iterator().asScala.map(_.toString).toList  # make compilation order deterministic
            sources
        finally: files.close()
