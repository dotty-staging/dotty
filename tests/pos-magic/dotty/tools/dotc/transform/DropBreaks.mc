# package dotty.tools
# package dotc
# package transform
from .ast import Trees, tpd
from .core import *
from .Decorators import *
from .NameKinds import BoundaryName
from .MegaPhase import *
from .Types import *
from .Contexts import *
from .Flags import *
from .DenotTransformers import *
from .Symbols import *
from .StdNames import *
from .Trees import *
from .util import Property
from .Constants import Constant
from .Flags import MethodOrLazy

object DropBreaks:
    val name: String = "dropBreaks"
    val description: String = "replace local Break throws by labeled returns"

    open class LabelUsage(open val goto: TermSymbol, open val enclMeth: Symbol):
        """ Usage data and other info associated with a Label symbol.
            @param  goto     the return-label to use for a labeled return.
            @param  enclMeth the enclosing method
        """
        var returnRefs: Int := 0
        """ The number of references to associated label that come from labeled returns"""

        var otherRefs: Int := 0
        """ The number of other references to associated label"""

        override open def toString() =
            s"LabelUsage({goto}, {enclMeth}, returnRefs = {returnRefs}, otherRefs = {otherRefs})"

    private val LabelUsages = new Property.Key[Map[Symbol, LabelUsage]]
    private val ShadowedLabels = new Property.Key[Set[Symbol]]

open class DropBreaks extends MiniPhase:
    """ Rewrites local Break throws to labeled returns.
        Drops `try` statements on breaks if no other uses of its label remain.
        A Break throw with a `Label` created by some enclosing boundary is replaced
        with a labeled return if

          - the throw and the boundary are in the same method, and
          - there is no try expression inside the boundary that encloses the throw.
    """
    from .DropBreaks import *
    from .tpd import *
    override open def phaseName: String = DropBreaks.name
    override open def description: String = DropBreaks.description
    override open def runsAfterGroupsOf: Set[String] = Set(ElimByName.name)

    # we want by-name parameters to be converted to closures

    private var enclosingBoundaries: Int := 0
    """ The number of boundary nodes enclosing the currently analized tree."""

    private object LabelTry:
        object GuardedThrow:
            def unapply(expr: Tree)(using Context): Option[(Symbol, Symbol)] =
                """ `(ex, local)` provided `expr` matches

                        if ex.label.eq(local) then ex.value else throw ex
                """
                match stripTyped(expr):
                case If(Apply(Select(ex: Ident, isSameLabelAs), (Ident(local) as lbl) :: Nil), Select(ex2: Ident, value), Apply(throww, (ex3: Ident) :: Nil)) if isSameLabelAs == nme.isSameLabelAs and local == nme.local and value == nme.value and throww.symbol == defn.throwMethod and ex.symbol == ex2.symbol and ex.symbol == ex3.symbol:
                    Some((ex.symbol, lbl.symbol))
                case If(Apply(Select(ex: Ident, isSameLabelAs), (Ident(local) as lbl) :: Nil), Literal(_), #[ in the case where the value is constant folded ]# Apply(throww, (ex3: Ident) :: Nil)) if isSameLabelAs == nme.isSameLabelAs and local == nme.local and throww.symbol == defn.throwMethod and ex.symbol == ex3.symbol and expr.tpe.isSingleton:
                    Some((ex.symbol, lbl.symbol))
                case _: `None`
        end GuardedThrow

        def unapply(tree: Tree)(using Context): Option[(Symbol, Tree)] =
            """ `(local, body)` provided `tree` matches

                    try body
                    catch case ex: Break =>
                      if ex.label.eq(local) then ex.value else throw ex
            """
            match stripTyped(tree):
            case Try(body, CaseDef(Bind(_, Typed(_, tpt)) as pat, EmptyTree, GuardedThrow(exc, local)) :: Nil, EmptyTree) if tpt.tpe.isRef(defn.BreakClass) and exc == pat.symbol:
                Some((local, body))
            case _: `None`
    end LabelTry

    private object BreakBoundary:
        def unapply(tree: Tree)(using Context): Option[(Symbol, Tree)] =
            """ `(local, body)` provided `tree` matches

                    { val local: Label[...] = ...; <LabelTry(local, body)> }
            """
            match stripTyped(tree):
            case Block((ValDef(nme.local, _, _) as vd) :: Nil, LabelTry(caughtAndRhs)) if vd.symbol.info.isRef(defn.LabelClass) and vd.symbol == caughtAndRhs._1:
                Some(caughtAndRhs)
            case _: `None`
    end BreakBoundary

    private object Break:
        private def isBreak(sym: Symbol)(using Context): Boolean =
            sym.name == nme.`break` and sym.owner == defn.boundaryModule.moduleClass

        def unapply(tree: Tree)(using Context): Option[(Symbol, Tree)] =
            """ `(local, arg)` provided `tree` matches

                   break[...](arg)(local)

                or `(local, ())` provided `tree` matches

                   break()(local)
            """
            match tree:
            case Apply(Apply(fn, args), id :: Nil) if isBreak(fn.symbol):
                match stripInlined(id):
                case (id: Ident):
                    arg =
                        match (args: @unchecked):
                        case arg :: Nil: arg
                        case Nil: unitLiteral.withSpan(tree.span)

                    Some((id.symbol, arg))
                case _: `None`
            case _: `None`
    end Break

    private def labelUsage(lbl: Symbol)(using Context): Option[LabelUsage] =
        """ The LabelUsage data associated with `lbl` in the current context"""
        [`uses` for usesMap in ctx.property(LabelUsages) for _ as `uses` in usesMap.get(lbl)]

    override open def prepareForBlock(tree: Block)(using Context): Context =
        """ If `tree` is a BreakBoundary, associate a fresh `LabelUsage` with its label."""
        match tree:
        case BreakBoundary(label, _):
            enclosingBoundaries += 1
            mapSoFar = ctx.property(LabelUsages).getOrElse(Map.empty)
            goto = newSymbol(ctx.owner, BoundaryName.fresh(), Synthetic | Label, tree.tpe)
            ctx.fresh.setProperty(
                LabelUsages,
                mapSoFar.updated(label, LabelUsage(goto, ctx.owner.enclosingMethod))
            )
        case _: ctx

    private def shadowLabels(using Context): Context =
        """ Include all enclosing labels in the `ShadowedLabels` context property.
            This means that breaks to these labels will not be translated to labeled
            returns while this context is valid.
        """
        match ctx.property(LabelUsages):
        case Some(usesMap):
            setSoFar = ctx.property(ShadowedLabels).getOrElse(Set.empty)
            ctx.fresh.setProperty(ShadowedLabels, setSoFar ++ usesMap.keysIterator)
        case _: ctx

    override open def prepareForTry(tree: Try)(using Context): Context =
        """ Need to suppress labeled returns if there is an intervening try"""
        if enclosingBoundaries == 0: ctx
        else:
            match tree:
            case LabelTry(_, _): ctx
            case _: shadowLabels

    override open def prepareForValDef(tree: ValDef)(using Context): Context =  # RHS be converted to a lambda
        if enclosingBoundaries != 0 and tree.symbol.`is`(Lazy) and tree.symbol.owner == ctx.owner.enclosingMethod:
            shadowLabels
        else: ctx

    override open def transformBlock(tree: Block)(using Context): Tree =
        """ If `tree` is a BreakBoundary, transform it as follows:
             - Wrap it in a labeled block if its label has local uses
             - Drop the try/catch if its label has no other uses
        """
        match tree:
        case BreakBoundary(label, expr):
            enclosingBoundaries -= 1
            val `uses` = ctx.property(LabelUsages).get(label)

            tree1 =
                if `uses`.otherRefs > 1:
                    # one non-local ref is always in the catch clause; this one does not count
                    tree
                else: expr

            report.log(i"trans boundary block {label} // {`uses`.returnRefs}, {`uses`.otherRefs}")
            if `uses`.returnRefs > 0: Labeled(`uses`.goto, tree1) else: tree1
        case _: tree

    private def isBreak(sym: Symbol)(using Context): Boolean =
        sym.name == nme.`break` and sym.owner == defn.boundaryModule.moduleClass

    private def transformBreak(tree: Tree, arg: Tree, lbl: Symbol)(using Context): Tree =
        report.log(i"transform break {tree}/{arg}/{lbl}")
        match labelUsage(lbl):
        case Some(usages: LabelUsage) if usages.enclMeth == ctx.owner.enclosingMethod and not ctx.property(ShadowedLabels).getOrElse(Set.empty).contains(lbl):
            usages.otherRefs -= 1
            usages.returnRefs += 1
            Return(arg, ref(usages.goto)).withSpan(arg.span)
        case _: tree

    override open def transformApply(tree: Apply)(using Context): Tree =
        """ Rewrite a break call

               ```
               break.apply[...](value)(using lbl)
               ```

            where `lbl` is a label defined in the current method and is not included in
            ShadowedLabels to

               return[target] arg

            where `target` is the `goto` return label associated with `lbl`.
            Adjust associated ref counts accordingly. The local refcount is increased
            and the non-local refcount is decreased, since the `lbl` implicit argument
            to `break` is dropped.
        """
        if enclosingBoundaries == 0: tree
        else:
            match tree:
            case Break(lbl, arg):
                match labelUsage(lbl):
                case Some(usages: LabelUsage) if usages.enclMeth == ctx.owner.enclosingMethod and not ctx.property(ShadowedLabels).getOrElse(Set.empty).contains(lbl):
                    usages.otherRefs -= 1
                    usages.returnRefs += 1
                    Return(arg, ref(usages.goto)).withSpan(arg.span)
                case _: tree
            case _: tree

    override open def transformIdent(tree: Ident)(using Context): Tree =
        """ If `tree` refers to an enclosing label, increase its non local recount.
            This increase is corrected in `transformInlined` if the reference turns
            out to be part of a BreakThrow to a local, non-shadowed label.
        """
        if enclosingBoundaries != 0: for _ as `uses` in labelUsage(tree.symbol): `uses`.otherRefs += 1
        tree
end DropBreaks
