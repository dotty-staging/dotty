# package dotty.tools.dotc
# package util
from .language import implicitConversions

object Spans:
    """ The offsets part of a full position, consisting of 2 or 3 entries:
          - start:  the start offset of the span, in characters from start of file
          - end  :  the end offset of the span
          - point:  if given, the offset where a single `^` would be logically placed

        Spans are encoded according to the following format in little endian:
        Start: unsigned 26 Bits (works for source files up to 64M)
        End: unsigned 26 Bits
        Point: unsigned 12 Bits relative to start
        NoSpan encoded as -1L (this is a normally invalid span because point would lie beyond end).
    """
    private inline val StartEndBits = 26
    private inline val StartEndMask = ((1: Long) << StartEndBits) - 1
    private inline val SyntheticPointDelta = (1 << (64 - StartEndBits * 2)) - 1

    inline val MaxOffset = StartEndMask.toInt
    """ The maximal representable offset in a span"""

    def offsetToInt(x: Int): Int =
        """ Convert offset `x` to an integer by sign extending the original
            field of `StartEndBits` width.
        """
        x << (32 - StartEndBits) >> (32 - StartEndBits)

    open class Span(open val coords: Long) extends AnyVal:
        """ A span indicates a range between a start offset and an end offset.
            Spans can be synthetic or source-derived. A source-derived span
            has in addition a point. The point lies somewhere between start and end. The point
            is roughly where the `^` would go if an error was diagnosed at that position.
            All quantities are encoded opaquely in a Long.
        """
        open def exists: Boolean = self != NoSpan
        """ Is this span different from NoSpan?"""

        open def start: Int =
            """ The start of this span."""
            assert(exists, "start of NoSpan")
            (coords & StartEndMask).toInt

        open def end: Int =
            """ The end of this span"""
            assert(exists, "end of NoSpan")
            ((coords >>> StartEndBits) & StartEndMask).toInt

        open def point: Int =
            """ The point of this span, returns start for synthetic spans"""
            assert(exists, "point of NoSpan")
            poff = pointDelta
            if (poff == SyntheticPointDelta): start else: start + poff

        open def pointMayBeIncorrect = pointDelta == 0 and end - start >= SyntheticPointDelta

        open def pointDelta: Int =
            """ The difference between point and start in this span"""
            (coords >>> (StartEndBits * 2)).toInt

        open def orElse(that: Span): Span = if (self.exists): self else: that

        open def union(that: Span): Span =
            """ The union of two spans. This is the least range that encloses
                both spans. It is always a synthetic span.
            """
            if (not self.exists): that
            else if (not that.exists): self
            else: Span(self.start `min` that.start, self.end `max` that.end, self.point)

        open def contains(that: Span): Boolean =
            """ Does the range of this span contain the one of that span?"""
            not that.exists or exists and (start <= that.start and end >= that.end)

        open def overlaps(that: Span): Boolean =
            """ Does the range of this span overlap with the range of that span at more than a single point?"""
            def containsInner(span: Span, offset: Int) = span.start < offset and offset < span.end
            exists and that.exists
            and (containsInner(self, that.start) or containsInner(self, that.end) or containsInner(that, self.start) or containsInner(that, self.end))

        open def isSynthetic: Boolean = pointDelta == SyntheticPointDelta
        """ Is this span synthetic?"""

        open def isSourceDerived: Boolean = not isSynthetic
        """ Is this span source-derived?"""

        open def isZeroExtent: Boolean = exists and start == end
        """ Is this a zero-extent span?"""

        open def shift(offset: Int): Span =
            """ A span where all components are shifted by a given `offset`
                relative to this span.
            """
            if (exists): fromOffsets(start + offset, end + offset, pointDelta) else: self

        open def focus: Span = if (exists): Span(point) else: NoSpan
        """ The zero-extent span with start and end at the point of this span"""

        open def startPos: Span = if (exists): Span(start) else: NoSpan
        """ The zero-extent span with start and end at the start of this span"""

        open def endPos: Span = if (exists): Span(end) else: NoSpan
        """ The zero-extent span with start and end at the end of this span"""

        open def withStart(start: Int): Span =
            """ A copy of this span with a different start"""
            if (exists):
                fromOffsets(start, self.end, if (isSynthetic): SyntheticPointDelta else: self.point - start)
            else: self

        open def withEnd(end: Int): Span =
            """ A copy of this span with a different end"""
            if (exists): fromOffsets(self.start, end, pointDelta) else: self

        open def withPoint(point: Int): Span =
            """ A copy of this span with a different point"""
            if (exists): fromOffsets(self.start, self.end, point - self.start) else: self

        open def toSynthetic: Span = if (isSynthetic): self else: Span(start, end)
        """ A synthetic copy of this span"""

        override open def toString: String =
            val (left, right) = if (isSynthetic): ("<", ">") else: ("[", "]")
            if (exists): s"{left}{start}..{if (point == start): "" else: s"{point}.."}{end}{right}"
            else: s"{left}no position{right}"

        open def ==(that: Span): Boolean = self.coords == that.coords
        open def !=(that: Span): Boolean = self.coords != that.coords

    private def fromOffsets(start: Int, end: Int, pointDelta: Int) =
        #assert(start <= end || start == 1 && end == 0, s"$start..$end")
        new Span((start & StartEndMask).toLong | ((end & StartEndMask).toLong << StartEndBits) | (pointDelta.toLong << (StartEndBits * 2)))

    def Span(start: Int, end: Int): Span =
        """ A synthetic span with given start and end"""
        fromOffsets(start, end, SyntheticPointDelta)

    def Span(start: Int, end: Int, point: Int): Span =
        """ A source-derived span with given start, end, and point delta"""
        pointDelta = (point - start) `max` 0
        fromOffsets(start, end, if (pointDelta >= SyntheticPointDelta): 0 else: pointDelta)

    def Span(start: Int): Span = Span(start, start)
    """ A synthetic zero-extent span that starts and ends at given `start`."""

    val NoSpan: Span = Span(1, 0)
    """ A sentinel for a non-existing span"""

    into open class Coord(open val encoding: Int) extends AnyVal:
        """ The coordinate of a symbol. This is either an index or
            a zero-range span. Indices and spans convert to coordinates.
        """
        open def isIndex: Boolean = encoding > 0
        open def isSpan: Boolean = encoding <= 0

        open def toIndex: Int =
            assert(isIndex)
            encoding - 1

        open def toSpan: Span =
            assert(isSpan)
            if (self == NoCoord): NoSpan else: Span(-1 - encoding)

        override open def toString = if isSpan: s"{toSpan}" else: s"Coord(idx={toIndex})"

    def indexCoord(n: Int): Coord = new Coord(n + 1)
    """ An index coordinate"""

    def spanCoord(span: Span): Coord =
        """ A span coordinate"""
        if (span.exists): new Coord(-(span.point + 1)) else: NoCoord

    witness val given_Conversion_Int_Coord: Conversion[Int, Coord] = indexCoord(_)
    witness val given_Conversion_Span_Coord: Conversion[Span, Coord] = spanCoord(_)

    val NoCoord: Coord = new Coord(0)
    """ A sentinel for a missing coordinate"""
