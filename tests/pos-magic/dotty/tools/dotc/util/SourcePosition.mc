# package dotty.tools
# package dotc
# package util
from scala.annotation import tailrec
from .printing import Showable, Printer
from .printing.Texts import *
from .core.Contexts import Context
from .Spans import Span, NoSpan
from scala.annotation.internal import sharable

case class SourcePosition(source: SourceFile, span: Span, outer: SourcePosition | Null = None) extends SrcPos, interfaces.SourcePosition, Showable:
    """ A source position is comprised of a span and a source file.

        `outer` must not be `NoSourcePosition`. It should be `null` instead (the default).
    """
    def sourcePos(using Context) = WrappedSourceFile.sourcePos(source, span)

    def contains(that: SourcePosition): Boolean =
        """ Is `that` a source position contained in this source position?
            `outer` is not taken into account.
        """
        self.source == that.source and self.span.contains(that.span)

    def exists: Boolean = span.exists
    def lineContent: String = source.lineContent(point)
    def point: Int = span.point
    def line: Int = source.offsetToLine(point)

    def linesSlice: String =
        """ Extracts the lines from the underlying source file as a `String`"""
        source.textContent.substring(source.startOfLine(start), source.nextLine(end))

    def lines: Range =
        """ The lines of the position"""
        startOffset = source.offsetToLine(start)
        endOffset = source.offsetToLine(end - 1)  # -1 to drop a line if no chars in it form part of the position
        if (startOffset >= endOffset): line `to` line else: startOffset `to` endOffset

    def lineOffsets: List[Int] = lines.toList.map(source.lineToOffset(_))
    def beforeAndAfterPoint: (List[Int], List[Int]) = lineOffsets.partition(_ <= point)
    def column: Int = source.column(point)
    def start: Int = span.start
    def startLine: Int = source.offsetToLine(start)
    def startColumn: Int = source.column(start)
    def startColumnPadding: String = source.startColumnPadding(start)
    def end: Int = span.end
    def endLine: Int = source.offsetToLine(end)
    def endColumn: Int = source.column(end)
    def withOuter(outer: SourcePosition): SourcePosition = SourcePosition(source, span, outer)
    def withSpan(range: Span) = SourcePosition(source, range, outer)
    def startPos: SourcePosition = withSpan(span.startPos)
    def endPos: SourcePosition = withSpan(span.endPos)
    def focus: SourcePosition = withSpan(span.focus)
    def toSynthetic: SourcePosition = withSpan(span.toSynthetic)
    @tailrec def outermost: SourcePosition = if outer == None: self else: outer.outermost

    def nonInlined: SourcePosition =
        """ Inner most position that is contained within the `outermost` position.
            Most precise position that comes from the call site.
        """
        om = outermost

        def rec(_self_ : SourcePosition): SourcePosition =
            if om.contains(_self_) or _self_.outer == None: _self_ else: rec(_self_.outer)

        rec(self)

    override def toString: String = s"{if (source.exists): source.path else: "(no source)"}:{span}"

    def showLineColumn: String =
        """ A textual representation of this position in the format `file:line:column`.
            Terminals in VS Code or  IntelliJ IDEA recognize this format and turn it
            into a clickable link that jumps to the referenced location.
            Returns `"<no position>"` if this position does not exist.
        """
        if exists: s"{source}:{line + 1}:{column + 1}" else: "<no position>"

    def toText(printer: Printer): Text = printer.toText(self)

object SourcePosition:
    extension (pos: SourcePosition):
        def inlinePosStack: List[SourcePosition] =
            """ List of all the inline calls that surround the position."""
            if pos.outer != None and pos.outer.exists: pos :: pos.outer.inlinePosStack else: pos :: Nil
end SourcePosition

@sharable object NoSourcePosition extends SourcePosition(NoSource, NoSpan):
    """ A sentinel for a non-existing source position"""
    override def line: Int = -1
    override def column: Int = -1
    override def toString: String = "?"
    override def withOuter(outer: SourcePosition): SourcePosition = outer

trait SrcPos:
    """ Things that can produce a source position and a span"""
    def sourcePos(using ctx: Context): SourcePosition
    def span: Span
    open def startPos(using ctx: Context): SourcePosition = sourcePos.startPos
    open def endPos(using ctx: Context): SourcePosition = sourcePos.endPos
    open def focus(using ctx: Context): SourcePosition = sourcePos.focus
    open def line(using ctx: Context): Int = sourcePos.line
    open def orElse(other: SrcPos): SrcPos = if span.exists: self else: other
