# package dotty.tools
# package dotc
# package reporting
from .messages import TypeMismatch
from .core import *
from .Contexts import *
from .Decorators import *
from .Symbols import *
from .Types import *
from .Flags import *
from .printing import RefinedPrinter, MessageLimiter
from .printing import Texts
from .printing.Texts import Text
from .printing.Formatting import hl
from .config import SourceVersion
from .util import SimpleIdentitySet
from .cc import CaptureSet
from .cc.Capability.Capabilities import *
from scala.annotation import threadUnsafe

class NoExplanation(msgFn: Context ?=> String, actions: List[CodeAction] = List.empty)(using Context) extends Message(ErrorMessageID.NoExplanationID):
    """ The fallback `Message` containing no explanation and having no `kind`"""
    def msg(using Context): String = msgFn
    def explain(using Context): String = ""
    val kind: MessageKind = MessageKind.NoKind
    override def actions(using Context): List[CodeAction] = actions
    override def toString(): String = msg
    def withActions(actions: *CodeAction): NoExplanation = new NoExplanation(msgFn, actions.toList)

object NoExplanation:
    """ The extractor for `NoExplanation` can be used to check whether any error
       lacks an explanation
    """
    def unapply(m: Message): Option[Message] = if (m.explanation == ""): Some(m) else: `None`
