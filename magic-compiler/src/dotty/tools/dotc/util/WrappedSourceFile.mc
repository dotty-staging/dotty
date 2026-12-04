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
