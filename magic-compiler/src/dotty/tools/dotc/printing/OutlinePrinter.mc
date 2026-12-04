# package dotty.tools
# package dotc
# package printing
from .core import *
from .Texts import *
from .Flags import *
from .NameOps import *
from .StdNames import *
from .Contexts import *
from .Symbols import *
from .ast import Trees, untpd
from .Trees import *

object OutlinePrinter:
    def apply(_ctx: Context): Printer = new OutlinePrinter(_ctx)

open class OutlinePrinter #[private]# (_ctx: Context) extends RefinedPrinter(_ctx):
    """ A printer that elides known standard tree forms from the rhs of def and val.
       Typically used for printing Java trees which elide the rhs.
       Note that there may still be some differences if you compare before and after pickling.
    """
    open def shouldShowInfo(tsym: Symbol): Boolean =
        """ print the symbol infos of type params for the fake java constructor"""
        tsym != NoSymbol and:
            ctor = tsym.owner
            ctor.isAllOf(JavaDefined | PrivateLocal | Invisible) and ctor.isConstructor

    override open def paramsText[T <: Untyped](params: ParamClause[T]): Text =
        match (params: @unchecked):
        case untpd.TypeDefs(tparams) if shouldShowInfo(tparams.head.symbol):
            "[" ~ toText(tparams.map(_.symbol.info), ", ") ~ "]"
        case _: super.paramsText(params)

    #[ Typical patterns seen in output of typer for Java code, plus the output of unpickling an ELIDED tree ]#
    open def isElidableExpr[T <: Untyped](tree: Tree[T]): Boolean =
        match tree:
        case tree if tree.isEmpty: False
        case (tree: Ident[T]) if tree.name == nme.WILDCARD: True  # `ELIDED exprType`
        case (tree: Literal[T]): True  # e.g. `()`
        case (tree: Select[T]) if tree.symbol == defn.Predef_undefined: True  # e.g. `Predef.???`
        case Apply(Select(tree: New[T], nme.CONSTRUCTOR), Nil) if tree.tpt.typeOpt.typeSymbol.`is`(Module):
            True
        # e.g. `new foo.Foo$()` (rhs of a module val)
        case _:
            sys.error(s"Unexpected tree in OutlinePrinter: {tree.show}, {tree}")
            False

    override #[protected]# open def rhsValDef[T <: Untyped](tree: ValDef[T]): Text =
        if isElidableExpr(tree.rhs): " = " ~ "elided" ~ "[" ~ toText(tree.tpt) ~ "]"
        else: super.rhsValDef(tree)

    override #[protected]# open def rhsDefDef[T <: Untyped](tree: DefDef[T]): Text =
        if isElidableExpr(tree.rhs): " = " ~ "elided" ~ "[" ~ toText(tree.tpt) ~ "]"
        else: super.rhsDefDef(tree)
