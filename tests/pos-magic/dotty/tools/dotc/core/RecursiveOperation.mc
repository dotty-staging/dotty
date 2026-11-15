# package dotty.tools
# package dotc
# package core
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.printing import Showable
from dotty.tools.dotc.reporting import Message
from dotty.tools.dotc.util import NoSourcePosition, SrcPos
# If possible, we want to directly reference a Showable to avoid allocating a closure for every `handleRecursive` call
type RecursiveOperationDetails = Showable | (() => String)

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
    def blank(): RecursiveOperation = RecursiveOperation("", () => "", NoSourcePosition)

class RecursionOverflow(ops: List[RecursiveOperation])(using val ctx: Context) extends Throwable:
    """Thrown when recursing too deep, as an alternative to triggering a stack overflow.

       This is _not_ a TypeError because otherwise it would get caught early and there wouldn't be enough stack
       to properly display which operations caused it.

       @param ops the recursive operations, most recent first
    """
    # We aren't going to show the stack trace anyway so might as well save the perf cost of throwing
    override def fillInStackTrace(): Throwable = self

    private def opsString(rs: List[RecursiveOperation]): String =
        val maxShown = 20
        if (rs.lengthCompare(maxShown) > 0):
            i"{opsString(rs.take(maxShown / 2))}\n         |  ...\n         |{opsString(rs.takeRight(maxShown / 2))}"
        else: rs.map(_.explanation).mkString("\n  ", "\n|  ", "")

    def pos: SrcPos =
        ops.collectFirst:
            case op if op.pos != None and op.pos != NoSourcePosition: op.pos.nn
        .getOrElse(NoSourcePosition)

    def toMessage: Message =
        val mostCommon = ops.groupBy(_.title).toList.maxBy(_._2.length)._2
        val reason = opsString(mostCommon).stripMargin
        em"Recursion limit exceeded.\n        |Maybe there is an illegal cyclic reference?\n        |If that's not the case, you could try to increase the fuel and stack size: https://docs.scala-lang.org/overviews/compiler-options/compiling-deeply-nested-code.html\n        |For the unprocessed stack overflow trace, compile with -Xno-enrich-error-messages.\n        |A recurring operation is (inner to outer):\n        |{reason}"

object RecursionOverflow:
    def apply(rawOps: Array[RecursiveOperation], rawOverflowTitle: String, rawOverflowDetails: RecursiveOperationDetails, rawOverflowPosition: SrcPos | Null)(using Context): Throwable =
        """Creates a RecursionOverflow for the given operations + overflowing operation

           @param rawOps the recursive operations, most recent last
           rawOverflow* = The op that caused an overflow
        """
        val ops =
            RecursiveOperation(rawOverflowTitle, rawOverflowDetails, rawOverflowPosition) :: rawOps.map(_.copy()).reverse.toList

        new RecursionOverflow(ops)
