# package dotty.tools
# package dotc
# package transform
from .core import *
from .core.TypeErrors import TypeError
from .Symbols import *
from .Contexts import *
from .Types import *
from .ContextOps import *
from .Decorators import *
from .SymDenotations import *
from .Flags import *
from .NameKinds import *
from .Denotations import Denotation, SingleDenotation
from .ast import *
from .Names import Name
from .Phases import Phase
from .DenotTransformers import DenotTransformer, IdentityDenotTransformer, SymTransformer
from .NamerOps import linkConstructorParams
from .NullOpsDecorator import stripNull
from .typer.ErrorReporting import err
from .typer.ProtoTypes import AnySelectionProto, LhsProto
from .typer.TypeAssigner import seqLitType
from .typer import ConstFold
from .reporting.Message import Note
from .config.Printers import recheckr
from .util import Property
from .StdNames import nme
from .annotation import constructorOnly
from .annotation import tailrec
from .dotty.tools.dotc.cc.CaptureOps import boxed
from scala.collection import mutable

object TestRecheck:
    """ A class that can be used to test basic rechecking without any customaization"""
    open class Pre extends PreRecheck, IdentityDenotTransformer:
        override open def isEnabled(using Context) = ctx.settings.YrecheckTest.value

open class TestRecheck extends Recheck:
    open def phaseName: String = "recheck"
    override open def isEnabled(using Context) = ctx.settings.YrecheckTest.value
    open def newRechecker()(using Context): Rechecker = Rechecker(ctx)
