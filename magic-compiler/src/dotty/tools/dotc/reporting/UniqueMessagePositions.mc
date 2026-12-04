# package dotty.tools
# package dotc
# package reporting
from scala.collection import mutable
from .util import SourceFile
from .core.Contexts import *

trait UniqueMessagePositions extends Reporter:
    """ This trait implements `isHidden` so that multiple messages per position
       are suppressed, unless they are of increasing severity.
    """
    private val positions = mutable.Map.empty[(SourceFile, Integer), Diagnostic]

    extension (dia1: Diagnostic):
        private def hides(dia2: Diagnostic)(using Context): Boolean =
            if dia2.msg.showAlways: dia1.msg.getClass == dia2.msg.getClass else: dia1.level >= dia2.level

    override open def isHidden(dia: Diagnostic)(using Context): Boolean =
        """ Logs a position and returns true if it was already logged.
            @note  Two positions are considered identical for logging if they have the same point.
        """
        super.isHidden(dia)
        or dia.pos.exists and not ctx.settings.YshowSuppressedErrors.value and (dia.pos.start `to` dia.pos.end).exists(offset => positions.get((ctx.source, offset)).exists(_.hides(dia)))

    override open def markReported(dia: Diagnostic)(using Context): Unit =
        if dia.pos.exists:
            for offset in dia.pos.start `to` dia.pos.end:
                match positions.get((ctx.source, offset)):
                case Some(dia1) if dia1.hides(dia): ()
                case _: positions((ctx.source, offset)) := dia
        super.markReported(dia)
