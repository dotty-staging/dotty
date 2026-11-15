# package dotty.tools.dotc
# package core
# package tasty
from dotty.tools.tasty import TastyBuffer, TastyReader
from TastyBuffer import NameRef
from Contexts import *
from Decorators import *
from Names import Name
from TastyUnpickler import *
from util.Spans import offsetToInt
from dotty.tools.tasty.TastyFormat import ASTsSection, AttributesSection, CommentsSection, PositionsSection
from java.nio.file import Files, Paths
from dotty.tools.io import AbstractFile, JarArchive, Path
from scala.collection.immutable import BitSet
from scala.compiletime import uninitialized
from dotty.tools.tasty.TastyBuffer import Addr
from dotty.tools.dotc.core.Names import TermName

object TastyPrinter:
    def showContents(bytes: Array[Byte], noColor: Boolean): String =
        showContents(bytes, noColor, isBestEffortTasty = False, testPickler = False)

    def showContents(bytes: Array[Byte], noColor: Boolean, isBestEffortTasty: Boolean, testPickler: Boolean = False): String =
        val printer =
            if noColor: new TastyPrinter(bytes, isBestEffortTasty, testPickler)
            else: new TastyAnsiiPrinter(bytes, isBestEffortTasty, testPickler)

        printer.showContents()

    def main(args: Array[String]): Unit =
        # TODO: Decouple CliCommand from Context and use CliCommand.distill?
        val betastyOpt = "-Ywith-best-effort-tasty"
        val lineWidth = 80
        val line = "-" * lineWidth
        val noColor = args.contains("-color:never")
        val allowBetasty = args.contains(betastyOpt)
        var printLastLine := False

        def printTasty(fileName: String, bytes: Array[Byte], isBestEffortTasty: Boolean): Unit =
            println(line)
            println(fileName)
            println(line)
            println(showContents(bytes, noColor, isBestEffortTasty, testPickler = False))
            println()
            printLastLine := True

        for arg in args:  # skip  # skip
            if arg == "-color:never": ()
            else if arg == betastyOpt: ()
            else if arg.startsWith("-"): println(s"bad option '{arg}' was ignored")
            else if arg.endsWith(".tasty") or (allowBetasty and arg.endsWith(".betasty")):
                val path = Paths.get(arg)
                if Files.exists(path): printTasty(arg, Files.readAllBytes(path), arg.endsWith(".betasty"))
                else:
                    println("File not found: " + arg)
                    System.exit(1)
            else if arg.endsWith(".jar"):
                val jar = JarArchive.open(Path(arg))
                try:
                    for file in jar.deepIterator.filter(_.ext.isTasty):
                        printTasty(s"{arg} {file.path}", file.toByteArray, isBestEffortTasty = False)
                finally: jar.close()
            else:
                println(s"Not a '.tasty' or '.jar' file: {arg}")
                System.exit(1)
        if printLastLine: println(line)

class TastyPrinter(bytes: Array[Byte], isBestEffortTasty: Boolean, val testPickler: Boolean):
    {{<def this(bytes: Array[Byte]) = this(bytes, isBestEffortTasty = false, testPickler = false)>}}

    class TastyPrinterUnpickler extends TastyUnpickler(bytes, isBestEffortTasty):
        var namesStart: Addr := uninitialized
        var namesEnd: Addr := uninitialized

        override def readNames() =
            namesStart := reader.currentAddr
            super.readNames()
            namesEnd := reader.currentAddr

    private val unpickler: TastyPrinterUnpickler = new TastyPrinterUnpickler
    from unpickler import nameAtRef, unpickle

    private def printHeader(sb: StringBuilder): Unit =
        sb.append("Header:\n")
        if testPickler:
            # these fields are not stable when the TASTy/compiler versions change, so not useful for testing
            sb.append("  version: <elided>\n")
            sb.append("  tooling: <elided>\n")
            sb.append("     UUID: <elided>\n")
        else:
            val header = unpickler.header
            sb.append(s"  version: {header.majorVersion}.{header.minorVersion}.{header.experimentalVersion}\n")
            sb.append("  tooling: ").append(header.toolingVersion).append("\n")
            sb.append("     UUID: ").append(header.uuid).append("\n")

    private def printNames(sb: StringBuilder)(using refs: NameRefs): Unit =
        sb.append:
            sectionHeader(
                name = "Names",
                count = (unpickler.namesEnd.index - unpickler.namesStart.index).toString,
                base = showBase(unpickler.namesStart.index),
                lineEnd = True
            )
        for (name, idx) in nameAtRef.zipWithIndex:
            val index = nameStr("%6d".format(idx))
            sb.append(index).append(": ").append(refs.nameRefToString(NameRef(idx))).append("\n")

    def showContents(): String =
        val sb: StringBuilder = new StringBuilder

        witness val _anonymous_ : NameRefs =
            unpickle0(new SourceFileUnpickler)(using NameRefs.empty).getOrElse(NameRefs.empty)

        printHeader(sb)
        printNames(sb)
        unpickle0(new TreeSectionUnpickler(sb))
        unpickle0(new PositionSectionUnpickler(sb))
        unpickle0(new CommentSectionUnpickler(sb))
        unpickle0(new AttributesSectionUnpickler(sb))
        sb.result()

    def unpickle0[R](sec: PrinterSectionUnpickler[R])(using NameRefs): Option[R] =
        unpickle:
            new SectionUnpickler[R](sec.name):
                def unpickle(reader: TastyReader, nameAtRef: NameTable): R =
                    sec.unpickle0(reader.subReader(reader.startAddr, reader.endAddr))
                # fork so we can visit multiple times

    class TreeSectionUnpickler(sb: StringBuilder) extends PrinterSectionUnpickler[Unit](ASTsSection):
        from dotty.tools.tasty.besteffort.BestEffortTastyFormat import *  # superset on TastyFormat

        def unpickle0(reader: TastyReader)(using refs: NameRefs): Unit =
            from reader import *
            var indent := 0

            def newLine() =
                val length = treeStr("%6d".format(index(currentAddr) - index(startAddr)))
                sb.append(s"\n{length}:" + " " * indent)

            def printNat() = sb.append(treeStr(" " + readNat()))
            def printInt() = sb.append(treeStr(" " + readInt()))
            def printLongInt() = sb.append(treeStr(" " + readLongInt()))

            def printName() =
                val idx = readNat()
                sb.append(nameStr(" " + idx + " [" + refs.nameRefToString(NameRef(idx)) + "]"))

            def printTree(): Unit =
                newLine()
                val tag = readByte()
                sb.append(" ").append(astTagToString(tag))
                indent += 2
                if (tag >= firstLengthTreeTag):
                    val len = readNat()
                    sb.append(s"({lengthStr(len.toString)})")
                    val end = currentAddr + len
                    def printTrees() = until(end)(printTree())
                    match tag:
                    case RENAMED:
                        printName()
                        printName()
                    case VALDEF | DEFDEF | TYPEDEF | TYPEPARAM | PARAM | NAMEDARG | BIND:
                        printName()
                        printTrees()
                    case REFINEDtype | TERMREFin | TYPEREFin | SELECTin:
                        printName()
                        printTree()
                        printTrees()
                    case RETURN | HOLE | SELECTouter:
                        printNat()
                        printTrees()
                    case METHODtype | POLYtype | TYPELAMBDAtype:
                        printTree()
                        while (currentAddr.index < end.index and not isModifierTag(nextByte)):
                            printTree()
                            printName()
                        printTrees()
                    case PARAMtype:
                        printNat()
                        printNat()
                    case _: printTrees()
                    if (currentAddr != end):
                        sb.append(s"incomplete read, current = {currentAddr}, end = {end}\n")
                        goto(end)
                else if (tag >= firstNatASTTreeTag):
                    match tag:
                    case IDENT | IDENTtpt | SELECT | SELECTtpt | TERMREF | TYPEREF | SELFDEF: printName()
                    case _: printNat()
                    printTree()
                else if (tag >= firstASTTreeTag): printTree()
                else if (tag >= firstNatTreeTag):
                    match tag:
                    case TERMREFpkg | TYPEREFpkg | STRINGconst | IMPORTED: printName()
                    case BYTEconst | SHORTconst | INTconst | FLOATconst: printInt()
                    case LONGconst | DOUBLEconst: printLongInt()
                    case _: printNat()
                indent -= 2

            sb.append(sectionHeader("Trees", reader, lineEnd = False))
            while (not isAtEnd):
                printTree()
                newLine()
            sb.append("\n")

    class PositionSectionUnpickler(sb: StringBuilder) extends PrinterSectionUnpickler[Unit](PositionsSection):
        def unpickle0(reader: TastyReader)(using tastyName: NameRefs): Unit =
            from reader import *
            val posUnpickler = new PositionUnpickler(reader, tastyName)
            sb.append(sectionHeader("Positions", reader))
            val lineSizes = posUnpickler.lineSizes
            sb.append(s"  lines: {lineSizes.length}\n")
            sb.append(s"  line sizes:\n")
            val windowSize = 20
            for window in lineSizes.sliding(windowSize, windowSize):
                sb.append("     ").append(window.mkString(", ")).append("\n")
            # sb.append(posUnpickler.lineSizes.mkString("  line sizes: ", ", ", "\n"))
            sb.append("  positions:\n")
            val spans = posUnpickler.spans
            val sorted = spans.toSeq.sortBy(_._1.index)
            for (addr, pos) in sorted:
                sb.append(treeStr("%6d".format(addr.index)))
                sb.append(s": {offsetToInt(pos.start)} .. {pos.end}\n")
            val sources = posUnpickler.sourceNameRefs
            sb.append(s"\n  source paths:\n")
            val sortedPath = sources.toSeq.sortBy(_._1.index)
            for (addr, nameRef) in sortedPath:
                sb.append(treeStr("%6d".format(addr.index)))
                sb.append(": ")
                sb.append(nameStr(s"{nameRef.index} [{tastyName(nameRef.index)}]"))
                sb.append("\n")

    class CommentSectionUnpickler(sb: StringBuilder) extends PrinterSectionUnpickler[Unit](CommentsSection):
        def unpickle0(reader: TastyReader)(using NameRefs): Unit =
            from reader import *
            val comments = new CommentUnpickler(reader).comments
            if not comments.isEmpty:
                sb.append(sectionHeader("Comments", reader))
                val sorted = comments.toSeq.sortBy(_._1.index)
                for (addr, cmt) in sorted:
                    sb.append(treeStr("%6d".format(addr.index)))
                    sb.append(s": {cmt.raw} (expanded = {cmt.isExpanded})\n")

    class AttributesSectionUnpickler(sb: StringBuilder) extends PrinterSectionUnpickler[Unit](AttributesSection):
        from dotty.tools.tasty.TastyFormat import *

        def unpickle0(reader: TastyReader)(using nameAtRef: NameRefs): Unit =
            from reader import *
            sb.append(sectionHeader("Attributes", reader))
            while not isAtEnd:
                # TODO: Should we elide attributes under testPickler? (i.e.
                #   if we add new attributes many check files will need to be updated)
                val tag = readByte()
                sb.append("  ").append(attributeTagToString(tag))
                if isBooleanAttrTag(tag): ()
                else if isStringAttrTag(tag):
                    val utf8Ref = readNameRef()
                    val value = nameAtRef(utf8Ref.index).toString
                    sb.append(nameStr(s" {utf8Ref.index} [{value}]"))
                sb.append("\n")
            sb.result()

    class NameRefs(sourceFileRefs: Set[NameRef]) extends (Int => TermName):
        private val isSourceFile = sourceFileRefs.map(_.index).to(BitSet)
        def nameRefToString(ref: NameRef): String = self(ref.index).debugString
        def apply(ref: Int): TermName = if isSourceFile(ref): NameRefs.elidedSourceFile else: nameAtRef(ref)

    object NameRefs:
        from dotty.tools.dotc.core.Names import termName
        private val elidedSourceFile = termName("<elided source file name>")
        val empty = NameRefs(Set.empty)

    class SourceFileUnpickler extends PrinterSectionUnpickler[NameRefs](PositionsSection):
        def unpickle0(reader: TastyReader)(using nameAtRef: NameRefs): NameRefs =
            if not testPickler: return NameRefs.empty
            val buf = Set.newBuilder[NameRef]
            val posUnpickler = new PositionUnpickler(reader, nameAtRef)
            val sources = posUnpickler.sourceNameRefs
            for (_, nameRef) in sources.iterator: buf += nameRef
            NameRefs(buf.result())

    private def showBase(index: Int): String =
        if testPickler: "<elided base index>" else: index.toString()

    private def sectionHeader(name: String, reader: TastyReader, lineEnd: Boolean = True): String =
        val count = reader.endAddr.index - reader.startAddr.index
        sectionHeader(name, count.toString, showBase(reader.base), lineEnd)

    private def sectionHeader(name: String, count: String, base: String, lineEnd: Boolean): String =
        val suffix = if lineEnd: "\n" else: ""
        s"\n{name} ({count} bytes, starting from {base}):{suffix}"

    trait PrinterSectionUnpickler[T](val name: String):
        def unpickle0(reader: TastyReader)(using refs: NameRefs): T

    #[protected]# def nameStr(str: String): String = str
    #[protected]# def treeStr(str: String): String = str
    #[protected]# def lengthStr(str: String): String = str
