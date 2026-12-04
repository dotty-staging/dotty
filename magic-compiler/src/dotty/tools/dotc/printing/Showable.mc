# package dotty.tools.dotc
# package printing
from .core import *
from .Contexts import *
from .Texts import *
from .Decorators import *
from .config.Config import summarizeDepth

trait Showable extends Any:
    def toText(printer: Printer): Text
    """ The text representation of this showable element.
        This normally dispatches to a pattern matching
        method in Printers.
    """

    open def fallbackToText(printer: Printer): Text = toString
    """ A fallback text representation, if the pattern matching
        in Printers does not have a case for this showable element
    """

    open def show(using Context): String = toText(ctx.printer).show
    """ The string representation of this showable element."""

    open def showIndented(margin: Int)(using Context): String = show.replace("\n", "\n" + " " * margin)
    """ The string representation with each line after the first one indented
        by the given given margin (in spaces).
    """

    open def showSummary(depth: Int = summarizeDepth)(using Context): String =
        """ The summarized string representation of this showable element.
            Recursion depth is limited to some smallish value. Default is
            Config.summarizeDepth.
        """
        show(using ctx.fresh.setProperty(MessageLimiter, MessageLimiter.Summarize(depth)))
