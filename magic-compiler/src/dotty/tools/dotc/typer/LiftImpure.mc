# package dotty.tools
# package dotc
# package typer
from .core import *
from .ast import Trees, untpd, tpd
from .Contexts import *
from .Types import *
from .Flags import *
from .Symbols import *
from .Names import *
from .NameKinds import UniqueName
from .util.Spans import *
from .collection import mutable
from .Trees import *

open class LiftImpure extends Lifter:
    """ Lift all impure arguments"""
    open def noLift(expr: tpd.Tree)(using Context): Boolean = tpd.isPureExpr(expr)

object LiftImpure extends LiftImpure
