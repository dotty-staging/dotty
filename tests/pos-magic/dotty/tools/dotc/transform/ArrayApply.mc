# package dotty.tools
# package dotc
# package transform
from .ast import tpd
from .core import *
from .Contexts import *
from .Decorators import *
from .Symbols import *
from .Flags import *
from .StdNames import *
from .reporting import trace
from .util import Property
from .MegaPhase import *

open class ArrayApply extends MiniPhase:
    """ This phase rewrites calls to `Array.apply` to a direct instantiation of the array in the bytecode.

        Transforms `scala.Array.apply([....])` and `scala.Array.apply(..., [....])` into `[...]`
    """
    from .tpd import *
    override open def phaseName: String = ArrayApply.name
    override open def description: String = ArrayApply.description
    private val TransformListApplyBudgetKey = new Property.Key[Int]

    private def transformListApplyBudget(using Context) =
        ctx.property(TransformListApplyBudgetKey).getOrElse(8)
    # default is 8, as originally implemented in nsc

    override open def prepareForApply(tree: Apply)(using Context): Context =
        match tree:
        case SeqApplyArgs(elems):
            ctx.fresh.setProperty(TransformListApplyBudgetKey, transformListApplyBudget - elems.length)
        case _: ctx

    override open def transformApply(tree: Apply)(using Context): Tree =
        if isArrayModuleApply(tree.symbol):
            match tree.args:
            case StripAscription(Apply(wrapRefArrayMeth, (seqLit: JavaSeqLiteral) :: Nil)) :: ct :: Nil if defn.WrapArrayMethods().contains(wrapRefArrayMeth.symbol) and elideClassTag(ct):
                seqLit
            case elem0 :: StripAscription(Apply(wrapRefArrayMeth, (seqLit: JavaSeqLiteral) :: Nil)) :: Nil if defn.WrapArrayMethods().contains(wrapRefArrayMeth.symbol):
                JavaSeqLiteral(elem0 :: seqLit.elems, seqLit.elemtpt)
            case _: tree
        else:
            match tree:
            case SeqApplyArgs(elems) if transformListApplyBudget > 0 or elems.isEmpty:
                consed =
                    elems.foldRight(ref(defn.NilModule)): (elem, acc) =>
                        New(defn.ConsType, List(elem.ensureConforms(defn.ObjectType), acc))

                consed.cast(tree.tpe)
            case _: tree

    private def isArrayModuleApply(sym: Symbol)(using Context): Boolean =
        sym.name == nme.apply
        and (sym.owner == defn.ArrayModuleClass or (sym.owner == defn.IArrayModuleClass and not sym.`is`(Extension)))

    private def isSeqApply(tree: Tree)(using Context): Boolean =
        tree.symbol.name == nme.apply and appliedCore(tree).matchWith:
            case Select(qual, _):
                sym = qual.symbol
                sym == defn.ListModule or sym == defn.ListModuleAlias or sym == defn.SeqModule or sym == defn.SeqModuleAlias
                or sym == defn.CollectionSeqType.symbol.companionModule
            case _: False

    private object SeqApplyArgs:
        def unapply(tree: Apply)(using Context): Option[List[Tree]] =
            if isSeqApply(tree):
                match tree.args:
                # <List or Seq>(a, b, c) ~> new ::(a, new ::(b, new ::(c, Nil))) but only for reference types
                case StripAscription(Apply(wrapArrayMeth, List(StripAscription(rest: JavaSeqLiteral)))) :: Nil if rest.elems.isEmpty or defn.WrapArrayMethods().contains(wrapArrayMeth.symbol):
                    Some(rest.elems)
                case _: `None`
            else: `None`

    private def elideClassTag(ct: Tree)(using Context): Boolean =
        """ Only optimize when classtag if it is one of
            - `ClassTag.apply(classOf[XYZ])`
            - `ClassTag.apply(java.lang.XYZ.Type)` for boxed primitives `XYZ``
            - `ClassTag.XYZ` for primitive types
        """
        match ct:
        case Apply(_, rc :: Nil) if ct.symbol == defn.ClassTagModule_apply:
            match rc:
            case (_: Literal): True  # ClassTag.apply(classOf[XYZ])
            case (rc: RefTree) if rc.name == nme.TYPE_ :
                # ClassTag.apply(java.lang.XYZ.Type)
                defn.ScalaBoxedClasses().contains(rc.symbol.maybeOwner.companionClass)
            case _: False
        case Apply(ctm: RefTree, _) if ctm.symbol.maybeOwner.companionModule == defn.ClassTagModule:
            # ClassTag.XYZ
            nme.ScalaValueNames.contains(ctm.name)
        case _: False

    object StripAscription:
        def unapply(tree: Tree)(using Context): Some[Tree] =
            match tree:
            case Typed(expr, _): unapply(expr)
            case _: Some(tree)

object ArrayApply:
    val name: String = "arrayApply"
    val description: String = "optimize `scala.Array.apply`"
