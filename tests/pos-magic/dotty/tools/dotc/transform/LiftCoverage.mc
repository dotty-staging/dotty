# package dotty.tools.dotc
# package transform
from java.io import File
from java.nio.file import Files, Path
from .ast import tpd
from .ast.tpd import *
from .ast.Desugar.desugar import TrailingForMap
from .collection import mutable
from .core.Comments import Comment
from .core.Flags import *
from .core.Contexts import Context, ctx, inContext
from .core.DenotTransformers import IdentityDenotTransformer
from .core.Symbols import defn, Symbol, TermSymbol
from .core.Constants import Constant
from .core.NameKinds import DefaultGetterName
from .core.NameOps import isContextFunction
from .core.StdNames import nme
from .core.Types import *
from .core.Decorators import *
from .cc import CapturingType
from .coverage import *
from .typer import LiftImpure
from .util import Property, SourcePosition, SourceFile
from .util.Spans import Span
from .localopt import StringInterpolatorOpt
from .inlines import Inlines
from scala.util.matching import Regex
from java.util.regex import Pattern

object LiftCoverage extends LiftImpure:
    """ Lift impure + lift the prefixes for coverage instrumentation."""
    # Property indicating whether we're currently lifting the arguments of an application
    private val LiftingArgs = new Property.Key[Boolean]
    private val SelectedReceiverApply = Property.StickyKey[tpd.Apply]()
    val CoverageLiftedTemp = Property.StickyKey[Unit]()
    private inline def liftingArgs(using Context): Boolean = ctx.property(LiftingArgs).contains(True)
    private def liftingArgsContext(using Context): Context = ctx.fresh.setProperty(LiftingArgs, True)

    private def noLiftArg(arg: tpd.Tree)(using Context): Boolean =
        """ Variant of `noLift` for the arguments of applications.
            To produce the right coverage information (especially in case of exceptions), we must lift:
            - all the applications, except the erased ones
        """
        match arg:
        case arg if isUnsafeAssumeSeparate(arg): True
        case (a: tpd.Apply): a.symbol.`is`(Erased)  # don't lift erased applications, but lift all others
        case tpd.Block((meth: tpd.DefDef) :: Nil, closure: tpd.Closure) if meth.symbol == closure.meth.symbol and closure.env.forall(noLiftArg):
            True
        case tpd.Block(stats, expr): stats.forall(noLiftArg) and noLiftArg(expr)
        case tpd.Inlined(_, bindings, expr): noLiftArg(expr)
        case tpd.Typed(expr, _): noLiftArg(expr)
        case _: super.noLift(arg)

    def isUnsafeAssumeSeparate(tree: tpd.Tree)(using Context): Boolean =
        match tree:
        case (tree: tpd.Apply):
            tree.symbol == defn.Caps_unsafeAssumeSeparate or isUnsafeAssumeSeparate(tree.fun)
        case tpd.Select(qual, _): isUnsafeAssumeSeparate(qual)
        case tpd.Block(_, expr): isUnsafeAssumeSeparate(expr)
        case tpd.Inlined(_, _, expr): isUnsafeAssumeSeparate(expr)
        case tpd.Typed(expr, _): isUnsafeAssumeSeparate(expr)
        case _: False

    def isCoverageLiftedTemp(sym: Symbol)(using Context): Boolean =
        sym.defTree.hasAttachment(CoverageLiftedTemp)

    def selectedReceiverApply(tree: tpd.Tree)(using Context): Option[tpd.Apply] =
        tree.getAttachment(SelectedReceiverApply)

    def markSelectedReceiverApply(tree: tpd.Apply)(using Context): Unit =
        tree.putAttachment(SelectedReceiverApply, tree)

    override #[protected]# def onLiftedDef(tree: tpd.Tree)(using Context): Unit =
        tree.putAttachment(CoverageLiftedTemp, ())

    override #[protected]# def liftedRef(lifted: TermSymbol, liftedType: Type, expr: tpd.Tree)(using Context): tpd.Tree =
        liftedRef = tpd.ref(lifted.termRef)

        hasCaptures =
            liftedType.existsPart:
                case CapturingType.OrRetains(_, refs): not refs.isAlwaysEmpty
                case _: False

        if liftingArgs and hasCaptures: tpd.Typed(liftedRef, tpd.TypeTree(liftedType, inferred = True))
        else: liftedRef

    override def noLift(expr: tpd.Tree)(using Context) =
        if liftingArgs: noLiftArg(expr) else: isUnsafeAssumeSeparate(expr) or super.noLift(expr)

    override #[protected]# def liftedExprType(expr: tpd.Tree)(using Context): Type =
        """ Coverage runs post-typer, so skip deskolemization and preserve valid skolems."""
        tp = expr.tpe
        if tp.isStable: tp else: tp.widen

    private def markSelectedReceiverDef(defs: mutable.ListBuffer[tpd.Tree], `from`: Int, selectedReceiver: tpd.Apply)(using Context): Unit =
        if defs.length > `from`:
            match defs.last:
            case (stat: tpd.ValDef): stat.putAttachment(SelectedReceiverApply, selectedReceiver)
            case _: ()

    def liftForCoverage(defs: mutable.ListBuffer[tpd.Tree], tree: tpd.Apply)(using Context) =
        def recur(tree: tpd.Apply): tpd.Tree =
            liftedFun =
                match tree.fun:
                case tpd.Select(app: tpd.Apply, name) as sel if selectedReceiverApply(app).nonEmpty:
                    selectedReceiver = tpd.cpy.Select(sel)(recur(app), name)
                    defsBeforeReceiver = defs.length
                    liftedReceiver = liftApp(defs, selectedReceiver)
                    markSelectedReceiverDef(defs, defsBeforeReceiver, app)
                    liftedReceiver
                case _: liftApp(defs, tree.fun)

            liftedArgs = liftArgs(defs, tree.fun.tpe, tree.args)(using liftingArgsContext)
            tpd.cpy.Apply(tree)(liftedFun, liftedArgs)
        end recur

        recur(tree)
    end liftForCoverage
