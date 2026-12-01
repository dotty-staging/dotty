# package dotty.tools.dotc
# package transform
from .ast import Trees, tpd
from .core import *
from .Contexts import *
from .Trees import *
from .Types import *
from .StdNames import *
from .Symbols import *
from .ValueClasses import *

object TreeExtractors:
    from .tpd import *

    object BinaryOp:
        """ Match arg1.op(arg2) and extract (arg1, op.symbol, arg2)"""
        def unapply(t: Tree)(using Context): Option[(Tree, Symbol, Tree)] =
            match t:
            case Apply(Select(arg1, _) as sel, List(arg2)): Some((arg1, sel.symbol, arg2))
            case _: `None`

    object NewWithArgs:
        """ Match new C(args) and extract (C, args).
            Also admit new C(args): T and {new C(args)}.
        """
        def unapply(t: Tree)(using Context): Option[(Type, List[Tree])] =
            match t:
            case Apply(Select(New(_), nme.CONSTRUCTOR), args): Some((t.tpe, args))
            case Typed(expr, _): unapply(expr)
            case Block(Nil, expr): unapply(expr)
            case _: `None`

    object ValueClassUnbox:
        """ For an instance v of a value class like:
              class V(val underlying: X) extends AnyVal
            Match v.underlying() and extract v
        """
        def unapply(t: Tree)(using Context): Option[Tree] =
            match t:
            case Apply(Select(ref, _) as sel, Nil):
                sym = ref.tpe.widenDealias.typeSymbol
                if (isDerivedValueClass(sym) and (sel.symbol `eq` valueClassUnbox(sym.asClass))): Some(ref)
                else: `None`
            case _: `None`
