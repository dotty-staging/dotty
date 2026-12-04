# package dotty.tools
# package dotc
# package reporting
from .core.Contexts import *

trait HideNonSensicalMessages extends Reporter:
    """This trait implements `isHidden` so that we avoid reporting non-sensical messages."""
    override open def isHidden(dia: Diagnostic)(using Context): Boolean =  # if there are no errors yet, report even if diagnostic is non-sensical  # defer forcing the message by calling hasErrors first
        """ Hides non-sensical messages, unless we haven't reported any error yet or
            `-Yshow-suppressed-errors` is set.
        """
        super.isHidden(dia)
        or hasErrors and dia.msg.isNonSensical and not ctx.settings.YshowSuppressedErrors.value
