# package dotty.tools
# package dotc
# package util
from .dotty.tools.io import *
from .Spans import *
from .core.Contexts import *
from .core.Decorators import *
from scala.io import Codec
from .Chars import *
from scala.annotation.internal import sharable
from scala.collection.mutable import ArrayBuilder
from scala.compiletime import uninitialized
from .dotty.tools.dotc.util.chaining import *
from java.io.File import separator
from java.net import URI
from java.nio.charset import StandardCharsets
from java.nio.file import FileSystemException, Paths
from java.util import Optional
from scala.annotation import threadUnsafe

object WrappedSourceFile:
    enum MagicHeaderInfo:
        case HasHeader(offset: Int, originalFile: SourceFile)
        case NoHeader

    from .MagicHeaderInfo import *

    def sourcePos(sourceFile: SourceFile, span: Span)(using Context): SourcePosition =
        """ Convert a (source, span) pair into a SourcePosition, remapping through the
            magic offset header if applicable.
        """
        match lookupMagicHeader(sourceFile):
        case HasHeader(offset, originalFile) if span.exists and span.start >= offset:
            originalFile.atSpan(span.shift(-offset))
        case _: sourceFile.atSpan(span)

    private def lookupMagicHeader(sourceFile: SourceFile)(using Context): MagicHeaderInfo =
        ctx.base.magicHeaderCache.getOrElseUpdate(sourceFile, local:
            magicHeader = ctx.settings.YmagicOffsetHeader.value
            if magicHeader.isEmpty: NoHeader
            else:
                text = sourceFile.textContent()
                headerQuoted = java.util.regex.Pattern.quote("///" + magicHeader)
                regex = s"(?m)^{headerQuoted}:(.+)$".r
                match regex.findFirstMatchIn(text):
                case Some(m):
                    sourceStartOffset = sourceFile.nextLine(m.start)
                    name = m.group(1).nn
                    src = ctx.getSource(name)
                    file = src.file
                    if file != None and file.exists: HasHeader(sourceStartOffset, src)
                    else:
                        report.warning(em"original source file not found: {name}")
                        NoHeader
                case `None`: NoHeader
        )

open class SourceFile(open val file: AbstractFile | Null, sourceRoot: AbstractFile, codec: Codec) extends interfaces.SourceFile:
    private var myContent: String | Null := None
    private var _maybeIncomplete: Boolean := False
    open def maybeIncomplete: Boolean = _maybeIncomplete
    private var cachedCharArrayContent: Array[Char] | Null := None

    @deprecated("Use `textContent` to not require a copy of the data.") override open def content(): Array[Char] =
        initialize(cachedCharArrayContent, cachedCharArrayContent := _, textContent().toCharArray)

    override open def textContent(): String =
        """ The contents of the original source file. Note that this can be empty, for example when
           the source is read from Tasty.
        """
        if file == None: ""
        else:
            initialize(myContent, myContent := _, local:
                try: new String(file.toByteArray, codec.charSet)
                except FileSystemException: ""
            )

    override open def name: String = if file `eq` None: "" else: file.name
    open val ext: FileExtension = if file `eq` None: FileExtension.Empty else: file.ext
    override open def path: String = if file `eq` None: "" else: file.path

    @threadUnsafe open lazy val pathRelativeToSourceRoot: String =
        if file `eq` None:
            # While this should not happen, it currently does due to known definitions being loaded without a source file
            ""
        else if file.isVirtual or sourceRoot.isVirtual:
            # This can happen when evaluating debug expressions with fake in-memory files
            file.path
        else:
            sourcePath = file.jpath.nn.toAbsolutePath.normalize
            refPath = sourceRoot.jpath.nn.toAbsolutePath.normalize
            if sourcePath.startsWith(refPath):
                # On Windows we can only relativize paths if root component matches:
                #     try refPath.relativize(sourcePath).toString
                #     catch case _: IllegalArgumentException => sourcePath.toString
                # As we already check that the prefix matches, the special handling for
                # Windows is not needed.
                #
                # Also, consistently use '/' as separator so any path loaded from anywhere
                # is guaranteed to have the same separator, otherwise we'd see, e.g., "a\path",
                # and wonder "is this a Windows 2-part path, or a non-Windows file name with a backslash in it?"
                refPath.relativize(sourcePath).toString.replace(java.io.File.separatorChar, c'/')
            else: file.path

    override open def jfile: Optional[JFile] = if file `eq` None: Optional.empty() else: file.jfile

    override open def equals(that: Any): Boolean =
        (self `eq` that.asInstanceOf[AnyRef]) or:
            match that:
            case (that: SourceFile): file == that.file
            case _: False

    override open def hashCode: Int = if file `eq` None: 0 else: file.hashCode
    open def apply(idx: Int): Char = textContent().charAt(idx)

    open def length: Int =
        """ length of the original source file
           Note that when the source is from Tasty, textContent() could be empty even though length > 0.
           Use textContent().length to determine the length of content().
        """
        if lineIndicesCache `ne` None: lineIndicesCache.last else: textContent().length

    open def exists: Boolean = True
    """ true for all source files except `NoSource`"""

    open def atSpan(span: Span): SourcePosition =
        if (span.exists): SourcePosition(self, span) else: NoSourcePosition

    private def calculateLineIndicesFromContents() =
        cs = textContent()
        buf = new ArrayBuilder.ofInt  # unboxed, unlike ArrayBuffer[Int]
        buf.sizeHint(cs.length / 30 + 2)  # guess a short average line length to avoid regrowing
        buf.addOne(0)
        var i := 0
        while i < cs.length:
            isLineBreak =
                ch = cs(i)
                # don't identify the CR in CR LF as a line break, since LF will do.
                if ch == CR: i + 1 == cs.length or cs(i + 1) != LF else: isLineBreakChar(ch)

            if isLineBreak: buf.addOne(i + 1)
            i += 1
        buf.addOne(cs.length)  # sentinel, so that findLine below works smoother
        buf.result()

    private var lineIndicesCache: Array[Int] := uninitialized

    private def lineIndices: Array[Int] =
        if lineIndicesCache `eq` None: lineIndicesCache := calculateLineIndicesFromContents()
        lineIndicesCache

    open def initialized: Boolean = lineIndicesCache != None

    open def setLineIndicesFromLineSizes(sizes: Array[Int]): Unit =
        lines = sizes.length
        indices = new Array[Int](lines + 1)
        var i := 0
        penultimate = lines - 1
        while i < penultimate:
            indices(i + 1) := indices(i) + sizes(i) + 1  # `+1` for the '\n' at the end of the line
            i += 1
        indices(lines) := indices(penultimate) + sizes(penultimate)  # last line does not end with '\n'
        lineIndicesCache := indices

    open def lineToOffset(index: Int): Int = lineIndices(index)
    """ Map line to offset of first character in line"""

    open def lineToOffsetOpt(index: Int): Option[Int] =
        """ Like `lineToOffset`, but doesn't crash if the index is out of bounds."""
        if (index < 0 or index >= lineIndices.length): `None` else: Some(lineToOffset(index))

    private var lastLine := 0
    """ A cache to speed up offsetToLine searches to similar lines"""

    open def offsetToLine(offset: Int): Int =
        """ Convert offset to line in this source file
            Lines are numbered from 0
        """
        lastLine := Util.bestFit(lineIndices, lineIndices.length, offset, lastLine)
        if (offset >= length): lastLine -= 1  # compensate for the sentinel
        lastLine

    open def startOfLine(offset: Int): Int =
        """ The index of the first character of the line containing position `offset`"""
        require(offset >= 0)
        lineToOffset(offsetToLine(offset))

    open def nextLine(offset: Int): Int =
        """ The start index of the line following the one containing position `offset`"""
        lineToOffset(offsetToLine(offset) + 1 `min` lineIndices.length - 1)

    open def lineContent(offset: Int): String =
        """ The content of the line containing position `offset`"""
        if textContent.isEmpty: "" else: textContent.substring(startOfLine(offset), nextLine(offset))

    open def column(offset: Int): Int =
        """ The column corresponding to `offset`, starting at 0"""
        idx = startOfLine(offset)
        offset - idx

    open def startColumnPadding(offset: Int): String =
        """ The padding of the column corresponding to `offset`, includes tabs"""
        var idx := startOfLine(offset)
        pad = new StringBuilder
        text = textContent()
        while (idx != offset):
            pad.append(if idx < text.length and text(idx) == c'\t': c'\t' else: c' ')
            idx += 1
        pad.result()

    override open def toString: String = if file `eq` None: "<no file>" else: file.toString

object SourceFile:
    witness def fromContext(using Context): SourceFile = ctx.source

    def virtual(name: String, content: String, maybeIncomplete: Boolean = False) =
        """ A source file with an underlying virtual file. The path is taken as a file system path
            with the local separator converted to "/". The last element of the path will be the simple name of the file.
        """
        new SourceFile(new VirtualFile(name.replace(separator, "/"), content.getBytes(StandardCharsets.UTF_8)), new VirtualFile("_root_", Array.emptyByteArray), Codec.UTF8).tap:
            _._maybeIncomplete := maybeIncomplete

    def virtual(uri: URI, content: String): SourceFile =
        """ A helper method to create a virtual source file for given URI."""
        virtual(java.nio.file.Path.of(uri).toString, content)

@sharable object NoSource extends SourceFile(None, new VirtualFile("_root_", Array.emptyByteArray), Codec.UTF8):
    override def exists: Boolean = False
    override def atSpan(span: Span): SourcePosition = NoSourcePosition
