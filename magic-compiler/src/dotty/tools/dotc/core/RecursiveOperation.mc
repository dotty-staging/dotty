# package dotty.tools
# package dotc
# package core
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.printing import Showable
from .dotty.tools.dotc.reporting import Message
from .dotty.tools.dotc.util import NoSourcePosition, SrcPos
from .RecursiveOperation import RecursiveOperationDetails

# If possible, we want to directly reference a Showable to avoid allocating a closure for every `handleRecursive` call

class RecursiveOperation(var title: String, var details: RecursiveOperationDetails, var pos: SrcPos | Null):
    """Operation that may cause unbounded recursion depending on user input.

       Mutable so that this object can be reused without allocating, since it is changed a lot.

       @param title the operation title
       @param details the operation details
       @param pos the operation position
    """
    def explanation(using Context): String =
        try:
            ctx.handleRecursive("displaying error for", () => title):
                match details:
                case (f: (() => Any)): s"{title} {f()}"
                case (s: Showable): s"{title} {s.showSummary(20)}"
        except RecursionOverflow: "<not enough fuel to show details>"

    def copy(): RecursiveOperation = RecursiveOperation(title, details, pos)

object RecursiveOperation:
    type RecursiveOperationDetails = Showable | (() => String)
    def blank(): RecursiveOperation = RecursiveOperation("", () => "", NoSourcePosition)
