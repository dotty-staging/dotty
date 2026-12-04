# package dotty.tools
# package dotc
# package core
# package tasty
from scala.compiletime import uninitialized
from scala.collection import mutable
from .dotty.tools.tasty import TastyFormat, TastyBuffer, TastyReader
from .TastyFormat import SOURCE
from .TastyBuffer import Addr, NameRef
from .util.Spans import *
from .Names import TermName

open class PositionUnpickler(reader: TastyReader, nameAtRef: Int => TermName):
    """ Unpickler for tree positions"""
    from .reader import *
    private var myLineSizes: Array[Int] := uninitialized
    private var mySpans: mutable.Map[Addr, Span] := uninitialized
    private var mySourceNameRefs: mutable.Map[Addr, NameRef] := uninitialized
    private var isDefined := False

    open def ensureDefined(): Unit =
        if (not isDefined):
            lines = readNat()
            myLineSizes := new Array[Int](lines)
            var i := 0
            while i < lines:
                # This should be `readNat()` per the spec,
                # but previous compiler versions had a bug and could write `-1` as a Nat
                lineSize = readLongNat()
                myLineSizes(i) += (if lineSize == 4294967295: -1 else: lineSize.toInt)
                i += 1
            mySpans := mutable.Map.empty[Addr, Span]
            mySourceNameRefs := mutable.Map.empty[Addr, NameRef]
            var curIndex := 0
            var curStart := 0
            var curEnd := 0
            while (not isAtEnd):
                header = readInt()
                if (header == SOURCE): mySourceNameRefs(Addr(curIndex)) := readNameRef()
                else:
                    addrDelta = header >> 3
                    hasStart = (header & 4) != 0
                    hasEnd = (header & 2) != 0
                    hasPoint = (header & 1) != 0
                    curIndex += addrDelta
                    assert(curIndex >= 0)
                    if (hasStart): curStart += readInt()
                    if (hasEnd): curEnd += readInt()
                    mySpans(Addr(curIndex)) :=
                        if (hasPoint): Span(curStart, curEnd, curStart + readInt()) else: Span(curStart, curEnd)
            isDefined := True

    private[tasty] open def spans: mutable.Map[Addr, Span] =
        ensureDefined()
        mySpans

    private[tasty] open def sourceNameRefs: mutable.Map[Addr, NameRef] =
        ensureDefined()
        mySourceNameRefs

    # Can include -1 entries for "unknown", as previous compiler versions had a bug
    private[tasty] open def lineSizes: Array[Int] =
        ensureDefined()
        myLineSizes

    open def spanAt(addr: Addr): Span = spans.getOrElse(addr, NoSpan)

    open def sourcePathAt(addr: Addr): String =
        sourceNameRefs.get(addr).fold("")(r => nameAtRef(r.index).toString)
