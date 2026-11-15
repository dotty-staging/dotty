# package dotty.tools.dotc
# package coverage
from java.nio.charset.StandardCharsets import UTF_8
from java.nio.file import Path, Paths, Files
from java.io import Writer
from scala.collection.mutable import StringBuilder
from scala.io import Source

object Serializer:
    """Serializes scoverage data.
       @see https://github.com/scoverage/scalac-scoverage-plugin/blob/main/serializer/src/main/scala/scoverage/serialize/Serializer.scala
    """
    private val CoverageFileName = "scoverage.coverage"
    private val CoverageDataFormatVersion = "3.0"
    def coverageFilePath(dataDir: String): Path = Paths.get(dataDir, CoverageFileName)

    def serialize(coverage: Coverage, dataDir: String): Unit =
        serialize(coverage, coverageFilePath(dataDir))
    """ Write out coverage data to the given data directory, using the default coverage filename"""

    def serialize(coverage: Coverage, file: Path): Unit =
        """ Write out coverage data to a file."""
        val writer = Files.newBufferedWriter(file)
        try: serialize(coverage, writer)
        finally: writer.close()

    def serialize(coverage: Coverage, writer: Writer): Unit =
        """ Write out coverage data (info about each statement that can be covered) to a writer."""
        def writeHeader(writer: Writer): Unit =
            writer.write:
                s"# Coverage data, format version: {CoverageDataFormatVersion}\n                      |# Statement data:\n                      |# - id\n                      |# - source path\n                      |# - package name\n                      |# - class name\n                      |# - class type (Class, Object or Trait)\n                      |# - full class name\n                      |# - method name\n                      |# - start offset\n                      |# - end offset\n                      |# - line number\n                      |# - symbol name\n                      |# - tree name\n                      |# - is branch\n                      |# - invocations count\n                      |# - is ignored\n                      |# - description (can be multi-line)\n                      |# '\f' sign\n                      |# ------------------------------------------\n                      |".stripMargin

        def writeStatement(stmt: Statement, writer: Writer): Unit =
            # Note: we write 0 for the count because we have not measured the actual coverage at this point
            writer.write:
                s"{stmt.id}\n                      |{stmt.location.sourcePath.escaped}\n                      |{stmt.location.packageName.escaped}\n                      |{stmt.location.className.escaped}\n                      |{stmt.location.classType}\n                      |{stmt.location.fullClassName.escaped}\n                      |{stmt.location.methodName.escaped}\n                      |{stmt.start}\n                      |{stmt.end}\n                      |{stmt.line}\n                      |{stmt.symbolName.escaped}\n                      |{stmt.treeName}\n                      |{stmt.branch}\n                      |0\n                      |{stmt.ignored}\n                      |{stmt.desc.escaped}\n                      |\f\n                      |".stripMargin

        writeHeader(writer)
        coverage.statements.toSeq.sortBy(_.id).foreach(stmt => writeStatement(stmt, writer))

    def deserialize(file: Path): Coverage =
        val source = Source.fromFile(file.toFile(), UTF_8.name())
        try: deserialize(source.getLines())
        finally: source.close()

    def deserialize(lines: Iterator[String]): Coverage =
        def toStatement(lines: Iterator[String]): Statement =
            val id: Int = lines.next().toInt
            val sourcePath = lines.next().unescaped
            val packageName = lines.next().unescaped
            val className = lines.next().unescaped
            val classType = lines.next()
            val fullClassName = lines.next().unescaped
            val method = lines.next().unescaped
            val loc = Location(packageName, className, fullClassName, classType, method, sourcePath)
            val start: Int = lines.next().toInt
            val end: Int = lines.next().toInt
            val lineNo: Int = lines.next().toInt
            val symbolName: String = lines.next().unescaped
            val treeName: String = lines.next()
            val branch: Boolean = lines.next().toBoolean
            val count: Int = lines.next().toInt
            val ignored: Boolean = lines.next().toBoolean
            val desc = lines.map(_.unescaped).toList.mkString("\n")
            Statement(loc, id, start, end, lineNo, desc, symbolName, treeName, branch, ignored)

        val headerFirstLine = lines.next()
        require(
            headerFirstLine == s"# Coverage data, format version: {CoverageDataFormatVersion}",
            "Wrong file format"
        )
        val linesWithoutHeader = lines.dropWhile(_.startsWith("#"))
        val coverage = Coverage()
        while linesWithoutHeader.nonEmpty:
            val oneStatementLines = linesWithoutHeader.takeWhile(_ != "\f")
            coverage.addStatement(toStatement(oneStatementLines))
        coverage

    extension (str: String):
        private def escaped: String =
            " Makes a String suitable for output in the coverage statement data as a single line.\nEscaped characters: '\\\\' (backslash), '\\n', '\\r', '\\f'"
            val builder = StringBuilder(str.length)
            var i := 0
            while i < str.length:
                match str.charAt(i):
                case "\\": builder ++= "\\\\"
                case "\n": builder ++= "\\n"
                case "\r": builder ++= "\\r"
                case "\f": builder ++= "\\f"
                case c: builder += c
                i += 1
            builder.result()

    extension (str: String):
        private def unescaped: String =
            """ Reverses `escaped`"""
            val builder = StringBuilder(str.length)
            var isEscape := False
            var i := 0
            while i < str.length:
                val c = str.charAt(i)
                if isEscape:
                    isEscape := False
                    match c:
                    case "\\": builder ++= "\\"
                    case "n": builder ++= "\n"
                    case "r": builder ++= "\r"
                    case "f": builder ++= "\f"
                    case _: builder += c
                else if c == "\\": isEscape := True
                else:
                    isEscape := False
                    builder += c
                i += 1
            builder.result()
