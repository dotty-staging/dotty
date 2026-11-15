# package dotty.tools.dotc
# package core
from Contexts import *
from Types import *

object NullOpsDecorator:
    """ Defines operations on nullable types and tree."""
    extension (_self_ : Type):
        def stripNull(stripFlexibleTypes: Boolean = True)(using Context): Type =
            """ Syntactically strips the nullability from this type.
                If the type is `T1 | ... | Tn`, and `Ti` references to `Null`,
                then return `T1 | ... | Ti-1 | Ti+1 | ... | Tn`.
                If this type isn't (syntactically) nullable, then returns the type unchanged.
                The type will not be changed if explicit-nulls is not enabled.
            """
            def strip(tp: Type): Type =
                val tpWiden = tp.widenDealias

                val tpStripped =
                    match tpWiden:
                    case OrType(lhs, rhs) as tp:
                        val llhs = strip(lhs)
                        val rrhs = strip(rhs)
                        if rrhs.isNullType: llhs
                        else if llhs.isNullType: rrhs
                        else: tp.derivedOrType(llhs, rrhs)
                    case AndType(tp1, tp2) as tp:
                        # We cannot `tp.derivedAndType(strip(tp1), strip(tp2))` directly,
                        # since `stripNull((A | Null) & B)` would produce the wrong
                        # result `(A & B) | Null`.
                        val tp1s = strip(tp1)
                        val tp2s = strip(tp2)
                        if (tp1s `ne` tp1) and (tp2s `ne` tp2): tp.derivedAndType(tp1s, tp2s) else: tp
                    case FlexibleType(hi) as tp:
                        val hi1 = strip(hi)
                        if stripFlexibleTypes: hi1 else: tp.derivedFlexibleType(hi1)
                    case TypeBounds(lo, hi) as tp: tp.derivedTypeBounds(strip(lo), strip(hi))
                    case tp: tp

                if tpStripped `ne` tpWiden: tpStripped else: tp

            strip(_self_)

        def isNullableUnion(using Context): Boolean =
            """ Is self (after widening and dealiasing) a type of the form `T | Null`?"""
            val stripped = _self_.stripNull(stripFlexibleTypes = False)
            stripped `ne` _self_

    from ast.tpd import *

    # cast the type of the tree to a non-nullable type
    extension (_self_ : Tree):
        def castToNonNullable(using Context): Tree =
            match _self_.typeOpt:
            case OrNull(tp): _self_.cast(tp)
            case _: _self_
end NullOpsDecorator
