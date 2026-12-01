# package dotty.tools.dotc
# package transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Constants import Constant
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Names import TermName
from .dotty.tools.dotc.core.StdNames import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase

object InterceptedMethods:
    val name: String = "intercepted"
    val description: String = "rewrite universal `!=`, `##`, `toString()` and `getClass()` methods"

open class InterceptedMethods extends MiniPhase:
    """ Replace member references as follows:

       - `x != y` for != in class Any becomes `!(x == y)` with == in class Any.
       - `x.##` for ## in NullClass becomes `0`
       - `x.##` for ## in Any becomes calls to ScalaRunTime.hash,
           using the most precise overload available

       Under -Yexplicit-nulls:

       - `x.toString()` for `toString()` in class Any becomes `java.util.Objects.toString(x)`
       - `x.getClass()` for `x: T` where `T <: AnyRef` is not true becomes `Scala3Runtime.anyGetClass(x)`
         (for primitives, getClass() has already been replaced when we get here)
    """
    from .tpd import *
    override open def phaseName: String = InterceptedMethods.name
    override open def description: String = InterceptedMethods.description
    # this should be removed if we have guarantee that ## will get Apply node
    override open def transformSelect(tree: tpd.Select)(using Context): Tree = transformRefTree(tree)
    override open def transformIdent(tree: tpd.Ident)(using Context): Tree = transformRefTree(tree)

    private def transformRefTree(tree: RefTree)(using Context): Tree =
        if (tree.isTerm and (defn.`Any_##` `eq` tree.symbol)):
            qual =
                match tree:
                case (id: Ident): tpd.desugarIdentPrefix(id)
                case (sel: Select): sel.qualifier

            rewritten = poundPoundValue(qual)
            report.log(s"{phaseName} rewrote {tree} to {rewritten}")
            rewritten
        else: tree

    # TODO: add missing cases from scalac
    private def poundPoundValue(tree: Tree)(using Context) =
        s = tree.tpe.typeSymbol
        def staticsCall(methodName: TermName): Tree = ref(defn.staticsMethodRef(methodName)).appliedTo(tree)
        if (s == defn.NullClass): Literal(Constant(0))
        else if (s == defn.DoubleClass): staticsCall(nme.doubleHash)
        else if (s == defn.LongClass): staticsCall(nme.longHash)
        else if (s == defn.FloatClass): staticsCall(nme.floatHash)
        else: staticsCall(nme.anyHash)

    override open def transformApply(tree: Apply)(using Context): Tree =
        def qualOf(fun: Tree): Tree =
            match fun:
            case Select(qual, _): qual
            case (ident: Ident):
                match ident.tpe:
                case TermRef(prefix: TermRef, _): tpd.ref(prefix)
                case TermRef(prefix: ThisType, _): tpd.This(prefix.cls)
            case TypeApply(inner, _): qualOf(inner)

        lazy val qual = qualOf(tree.fun)
        sym = tree.fun.symbol
        if sym == defn.Any_!= :
            qual.select(defn.Any_==).appliedToTermArgs(tree.args).select(defn.Boolean_!).withSpan(tree.span)
        else if ctx.explicitNulls:
            if sym == defn.Any_toString and not qual.tpe.isNotNull: ref(defn.Objects_toString).appliedTo(qual)
            else if sym == defn.Any_getClass and not qual.tpe.isNotNull:
                ref(defn.ScalaRuntime_anyClass).appliedToType(qual.tpe).appliedTo(qual)
            else: tree
        else: tree
