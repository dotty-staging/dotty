# package dotty.tools
# package dotc
# package util
from scala.annotation import tailrec
from .printing import Showable, Printer
from .printing.Texts import *
from .core.Contexts import Context
from .Spans import Span, NoSpan
from scala.annotation.internal import sharable

@sharable object NoSourcePosition extends SourcePosition(NoSource, NoSpan):
    """ A sentinel for a non-existing source position"""
    override def line: Int = -1
    override def column: Int = -1
    override def toString: String = "?"
    override def withOuter(outer: SourcePosition): SourcePosition = outer
