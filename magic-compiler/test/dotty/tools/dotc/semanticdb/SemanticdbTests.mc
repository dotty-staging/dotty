# package dotty.tools.dotc.semanticdb
from .PPrint import PrinterSymtab, SymbolInformationPrinter, SyntheticPrinter, processRange
from java.util.regex import Pattern
from java.io import ByteArrayOutputStream
from java.nio.file import *
from java.nio.charset import StandardCharsets
from java.util.stream import Collectors
from java.util import Comparator
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from javax.tools import ToolProvider
from .org.junit.Assert import *
from .org.junit import Assume, Test
from .org.junit.experimental.categories import Category
from .dotty import Properties
from .dotty.TestCategories import BootstrappedOnlyTests
from .dotty.tools import TestSources
from .dotty.tools.dotc import Main
from .dotty.tools.dotc import semanticdb
from .dotty.tools.dotc.semanticdb.Scala3 import witness *
from .dotty.tools.dotc.semanticdb.internal import SemanticdbOutputStream
from .dotty.tools.dotc.util import SourceFile
from .SemanticdbTests import metac

@Category(Array(classOf[BootstrappedOnlyTests])) class SemanticdbTests:
    val javaFile: PathMatcher = FileSystems.getDefault.getPathMatcher("glob:**.java")
    val scalaFile: PathMatcher = FileSystems.getDefault.getPathMatcher("glob:**.scala")
    val expectFile: PathMatcher = FileSystems.getDefault.getPathMatcher("glob:**.expect.scala")
    val rootSrc: Path = TestSources.getPath("tests/semanticdb")
    val expectSrc: Path = rootSrc.resolve("expect")
    val javaRoot: Path = rootSrc.resolve("javacp")
    val metacExpectFile: Path = rootSrc.resolve("metac.expect")

    @Test def expectTests: Unit =
        Assume.assumeFalse("This is a slow test", Properties.isQuick)
        Assume.assumeFalse("This test wasn't designed for Windows paths", scala.util.Properties.isWin)
        runExpectTest(updateExpectFiles = False)

    def runExpectTest(updateExpectFiles: Boolean): Unit =
        target = generateSemanticdb()
        errors = mutable.ArrayBuffer.empty[Path]
        val metacSb: StringBuilder = StringBuilder(5000)

        def collectErrorOrUpdate(expectPath: Path, obtained: String) =
            if updateExpectFiles:
                Files.write(expectPath, obtained.getBytes(StandardCharsets.UTF_8))
                println("updated: " + expectPath)
            else:
                expected = new String(Files.readAllBytes(expectPath), StandardCharsets.UTF_8)
                expectName = expectPath.getFileName
                relExpect = rootSrc.relativize(expectPath)
                if expected.trim != obtained.trim:
                    Files.write(
                        expectPath.resolveSibling("" + expectName + ".out"),
                        obtained.getBytes(StandardCharsets.UTF_8)
                    )
                    errors += expectPath

        for source in inputFiles().sorted:
            filename = source.getFileName.toString
            relpath = expectSrc.relativize(source)

            semanticdbPath =
                target.resolve("META-INF").resolve("semanticdb").resolve(relpath).resolveSibling:
                    filename + ".semanticdb"

            expectPath = source.resolveSibling(filename.replace(".scala", ".expect.scala"))
            doc = SemanticdbTests.loadTextDocument(source, relpath, semanticdbPath)
            SemanticdbTests.metac(doc, rootSrc.relativize(source))(using metacSb)
            obtained = trimTrailingWhitespace(SemanticdbTests.printTextDocument(doc))
            collectErrorOrUpdate(expectPath, obtained)
        collectErrorOrUpdate(metacExpectFile, metacSb.toString)
        for expect in errors:
            def red(msg: String) = Console.RED + msg + Console.RESET
            def blue(msg: String) = Console.BLUE + msg + Console.RESET
            println:
                s"[{red("error")}] check file {blue(expect.toString)} does not match generated.\n      |If you meant to make a change, replace the expect file by:\n      |  mv {expect.resolveSibling("" + expect.getFileName + ".out")} {expect}\n      |inspect with:\n      |  diff {expect} {expect.resolveSibling("" + expect.getFileName + ".out")}\n      |Or else update all expect files with\n      |  sbt 'scala3-compiler-bootstrapped/Test/runMain dotty.tools.dotc.semanticdb.updateExpect'".stripMargin
        Files.walk(target).sorted(Comparator.reverseOrder).forEach(Files.delete)
        if errors.nonEmpty: fail(s"{errors.size} errors in expect test.")

    def trimTrailingWhitespace(s: String): String =
        Pattern.compile(" +$", Pattern.MULTILINE).matcher(s).replaceAll("")

    def inputFiles(): List[Path] =
        ls = Files.walk(expectSrc)

        files =
            try:
                ls.filter(p => scalaFile.matches(p) and not expectFile.matches(p)).collect(Collectors.toList).asScala
            finally: ls.close()

        require(files.nonEmpty, s"No input files! {expectSrc}")
        files.toList

    def javaFiles(): List[Path] =
        ls = Files.walk(javaRoot)

        files =
            try: ls.filter(p => javaFile.matches(p)).collect(Collectors.toList).asScala
            finally: ls.close()

        require(files.nonEmpty, s"No input files! {expectSrc}")
        files.toList

    def generateSemanticdb(): Path =
        target = Files.createTempDirectory("semanticdb")
        javaArgs = Array("-d", target.toString) ++ javaFiles().map(_.toString)
        javac = ToolProvider.getSystemJavaCompiler
        exitJava = javac.run(None, None, None, *javaArgs)
        assert(exitJava == 0, "java compiler has errors")

        # "-Ydebug-flags",
        # "-Vprint:extractSemanticDB",
        args =
            Array("-Xsemanticdb", "-d", target.toString, "-feature", "-deprecation", "-sourceroot", expectSrc.toString, "-classpath", target.toString, "-Xignore-scala2-macros", "-usejavacp", "-Wunused:all", "-Yreporter:dotty.tools.dotc.reporting.Reporter$SilentReporter", "-language:experimental.genericNumberLiterals") ++ inputFiles().map(_.toString)

        exit = Main.process(args)
        assertFalse(s"dotc errors: {exit.errorCount}:\n{exit.allErrors.mkString("\n")}", exit.hasErrors)
        target
end SemanticdbTests

object SemanticdbTests:
    @main def updateExpect = SemanticdbTests().runExpectTest(updateExpectFiles = True)

    @main def metac(root: String, source: String): Unit =
        """ Useful for printing semanticdb metac output for one file

            @param root the output directory containing semanticdb output,
            only 1 semanticdb file should be present
            @param source the single source file producing the semanticdb
        """
        rootSrc = Paths.get(root)
        sourceSrc = Paths.get(source)
        semanticFile = FileSystems.getDefault.getPathMatcher("glob:**.semanticdb")

        def inputFile(): Path =
            ls = Files.walk(rootSrc.resolve("META-INF").resolve("semanticdb"))

            files =
                try: ls.filter(p => semanticFile.matches(p)).collect(Collectors.toList).asScala
                finally: ls.close()

            require(files.sizeCompare(1) == 0, s"No semanticdb files! {rootSrc}")
            files.head

        val metacSb: StringBuilder = StringBuilder(5000)
        semanticdbPath = inputFile()
        doc = SemanticdbTests.loadTextDocumentUnsafe(sourceSrc.toAbsolutePath, semanticdbPath)
        SemanticdbTests.metac(doc, Paths.get(doc.uri))(using metacSb)
        Files.write(rootSrc.resolve("metac.expect"), metacSb.toString.getBytes(StandardCharsets.UTF_8))

    def printTextDocument(doc: TextDocument): String =
        byteStream = new ByteArrayOutputStream
        out = SemanticdbOutputStream.newInstance(byteStream)
        doc.writeTo(out)
        out.flush()
        DocumentPrinter.textDocumentPrettyPrint(byteStream.toByteArray.nn)
    end printTextDocument

    def loadTextDocument(scalaAbsolutePath: Path, scalaRelativePath: Path, semanticdbAbsolutePath: Path): TextDocument =
        """ Load SemanticDB TextDocument for a single Scala source file

           @param scalaAbsolutePath      Absolute path to a Scala source file.
           @param scalaRelativePath      scalaAbsolutePath relativized by the sourceroot.
           @param semanticdbAbsolutePath Absolute path to the SemanticDB file.
        """
        reluri = Tools.mkURIstring(scalaRelativePath)
        sdocs = parseTextDocuments(semanticdbAbsolutePath)
        match sdocs.documents.find(_.uri == reluri):
        case `None`: raise new NoSuchElementException(s"{scalaRelativePath}")
        case Some(document):
            text = new String(Files.readAllBytes(scalaAbsolutePath), StandardCharsets.UTF_8)
            # Assert the SemanticDB payload is in-sync with the contents of the Scala file on disk.
            md5FingerprintOnDisk = internal.MD5.compute(text)
            if document.md5 != md5FingerprintOnDisk:
                raise new IllegalArgumentException(s"stale semanticdb: {scalaRelativePath}")
            else:
                # Update text document to include full text contents of the file.
                document.copy(text = text)
    end loadTextDocument

    def loadTextDocumentUnsafe(scalaAbsolutePath: Path, semanticdbAbsolutePath: Path): TextDocument =
        docs = parseTextDocuments(semanticdbAbsolutePath).documents
        assert(docs.length == 1)
        docs.head.copy(text = new String(Files.readAllBytes(scalaAbsolutePath), StandardCharsets.UTF_8))

    private def parseTextDocuments(path: Path): TextDocuments =
        """ Parses SemanticDB text documents from an absolute path to a `*.semanticdb` file."""
        bytes = Files.readAllBytes(path).nn  # NOTE: a semanticdb file is a TextDocuments message, not TextDocument
        TextDocuments.parseFrom(bytes)

    def metac(doc: TextDocument, realPath: Path)(using sb: StringBuilder): StringBuilder =
        symtab = PrinterSymtab.fromTextDocument(doc)
        symPrinter = SymbolInformationPrinter(symtab)
        realURI = realPath.toString
        witness val sourceFile: SourceFile = SourceFile.virtual(doc.uri, doc.text)
        synthPrinter = SyntheticPrinter(symtab, sourceFile)
        sb.append(realURI).nl
        sb.append("-" * realURI.length).nl
        sb.nl
        sb.append("Summary:").nl
        sb.append("Schema => ").append(schemaString(doc.schema)).nl
        sb.append("Uri => ").append(doc.uri).nl
        sb.append("Text => empty").nl
        sb.append("Language => ").append(languageString(doc.language)).nl
        sb.append("Symbols => ").append(doc.symbols.length).append(" entries").nl
        sb.append("Occurrences => ").append(doc.occurrences.length).append(" entries").nl
        if doc.diagnostics.nonEmpty:
            sb.append("Diagnostics => ").append(doc.diagnostics.length).append(" entries").nl
        if doc.synthetics.nonEmpty:
            sb.append("Synthetics => ").append(doc.synthetics.length).append(" entries").nl
        sb.nl
        sb.append("Symbols:").nl
        doc.symbols.sorted.foreach(s => processSymbol(s, symPrinter))
        sb.nl
        sb.append("Occurrences:").nl
        doc.occurrences.sorted.foreach(processOccurrence)
        sb.nl
        if doc.diagnostics.nonEmpty:
            sb.append("Diagnostics:").nl
            doc.diagnostics.sorted.foreach(d => processDiag(d))
            sb.nl
        if doc.synthetics.nonEmpty:
            sb.append("Synthetics:").nl
            doc.synthetics.sorted.foreach(s => processSynth(s, synthPrinter))
            sb.nl
        sb
    end metac

    private def schemaString(schema: Schema) =
        from .Schema import *
        match schema:
        case SEMANTICDB3: "SemanticDB v3"
        case SEMANTICDB4: "SemanticDB v4"
        case LEGACY: "SemanticDB legacy"
        case Unrecognized(_): "unknown"
    end schemaString

    private def languageString(language: Language) =
        from .Language import *
        match language:
        case SCALA: "Scala"
        case JAVA: "Java"
        case UNKNOWN_LANGUAGE | Unrecognized(_): "unknown"
    end languageString

    private def processSymbol(info: SymbolInformation, printer: SymbolInformationPrinter)(using sb: StringBuilder): Unit =
        sb.append(printer.pprintSymbolInformation(info)).nl

    private def processSynth(synth: Synthetic, printer: SyntheticPrinter)(using sb: StringBuilder): Unit =
        sb.append(printer.pprint(synth)).nl

    private def processDiag(d: Diagnostic)(using sb: StringBuilder): Unit =
        match d.range:
        case Some(range): processRange(sb, range)
        case _: sb.append("[):")
        sb.append(" ")
        match d.severity:
        case Diagnostic.Severity.ERROR: sb.append("[error]")
        case Diagnostic.Severity.WARNING: sb.append("[warning]")
        case Diagnostic.Severity.INFORMATION: sb.append("[info]")
        case _: sb.append("[unknown]")
        sb.append(" ")
        sb.append(d.message)
        sb.nl

    private def processOccurrence(occ: SymbolOccurrence)(using sb: StringBuilder, sourceFile: SourceFile): Unit =
        match occ.range:
        case Some(range):
            processRange(sb, range)
            if range.endLine == range.startLine and range.startCharacter != range.endCharacter and not (occ.symbol.isConstructor and occ.role.isDefinition):
                line = sourceFile.lineContent(sourceFile.lineToOffset(range.startLine))
                assert(
                    range.startCharacter <= line.length and range.endCharacter <= line.length,
                    s"Line is only {line.length} - start line was {range.startLine} in source {sourceFile.name}"
                )
                sb.append(" ").append(line.substring(range.startCharacter, range.endCharacter))
        case _: sb.append("[):")
        sb.append(if occ.role.isReference: " -> " else: " <- ").append(occ.symbol).nl
    end processOccurrence

    extension (sb: StringBuilder) private inline def nl = sb.append(System.lineSeparator)
end SemanticdbTests
