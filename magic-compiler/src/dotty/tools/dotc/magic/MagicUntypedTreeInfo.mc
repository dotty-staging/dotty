# package dotty.tools
# package dotc
# package magic
from .ast import *
from .core import *
from .Contexts import Context
from .StdNames import nme, tpnme
from .Trees import *

trait MagicUntypedTreeInfo extends UntypedTreeInfo:
    val self: Trees.Instance[Untyped]
    private val _self_ : {self} = self
    from .untpd import *

    override open def isRepeatedParamType(tree: Tree)(using Context): Boolean =
        """ Also recognizes a Magic repeated parameter type `*T`"""
        match stripByNameType(tree):
        case PrefixOp(Ident(tpnme.raw.STAR), _): True
        case _: super.isRepeatedParamType(tree)

    override open def isSpread(tree: Tree)(using Context): Boolean =
        """ Is this argument node of the form * <expr>, or is it a reference to
            such an argument ? The latter case can happen when an argument is lifted.
        """
        match unbind(tree):
        case untpd.PrefixOp(Ident(nme.raw.STAR), tree): True
        case _: super.isSpread(tree)

    override open def refersTo(arg: untpd.Tree, param: untpd.ValDef)(using Context): Boolean =
        match arg:
        case untpd.PrefixOp(Ident(nme.raw.STAR), arg1): refersTo(arg1, param)
        case _: super.refersTo(arg, param)
