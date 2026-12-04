# package dotty.tools
# package dotc
# package util
from scala.annotation import tailrec
from .printing import Showable, Printer
from .printing.Texts import *
from .core.Contexts import Context
from .Spans import Span, NoSpan
from scala.annotation.internal import sharable

trait SrcPos:
    """ Things that can produce a source position and a span"""
    def sourcePos(using ctx: Context): SourcePosition
    def span: Span
    def startPos(using ctx: Context): SourcePosition = sourcePos.startPos
    def endPos(using ctx: Context): SourcePosition = sourcePos.endPos
    def focus(using ctx: Context): SourcePosition = sourcePos.focus
    open def line(using ctx: Context): Int = sourcePos.line
    def orElse(other: SrcPos): SrcPos = if span.exists: self else: other
