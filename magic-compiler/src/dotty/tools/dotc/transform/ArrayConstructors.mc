# package dotty.tools.dotc
# package transform
from .core import *
from .MegaPhase import *
from .Contexts import *
from .Symbols import *
from .Types import *
from .StdNames import *
from .dotty.tools.dotc.ast import tpd
from scala.collection.immutable import ::

open class ArrayConstructors extends MiniPhase:
    """ This phase rewrites calls to array constructors to newArray method in Dotty.runtime.Arrays module.

       It assummes that generic arrays have already been handled by typer(see Applications.convertNewGenericArray).
       Additionally it optimizes calls to scala.Array.ofDim functions by replacing them with calls to newArray with specific dimensions
    """
    from .ast.tpd import *
    override open def phaseName: String = ArrayConstructors.name
    override open def description: String = ArrayConstructors.description

    override open def transformApply(tree: tpd.Apply)(using Context): tpd.Tree =
        def expand(elemType: Type, dims: List[Tree]) =
            elemTypeNonVoid =
                if elemType.isValueSubType(defn.UnitType): defn.BoxedUnitClass.typeRef else: elemType

            tpd.newArray(
                elemTypeNonVoid,
                tree.tpe,
                tree.span,
                JavaSeqLiteral(dims, TypeTree(defn.IntClass.typeRef))
            )

        if (tree.fun.symbol `eq` defn.ArrayConstructor):
            val TypeApply(tycon, targ :: Nil) = (tree.fun: @unchecked)
            expand(targ.tpe, tree.args)
        else if ((tree.fun.symbol.maybeOwner `eq` defn.ArrayModuleClass) and (tree.fun.symbol.name `eq` nme.ofDim) and not tree.tpe.isInstanceOf[MethodicType]):
            val Apply(Apply(TypeApply(_, List(tp)), _), _) = (tree: @unchecked)
            cs = tp.tpe.classSymbol
            match tree.fun:
            case Apply(TypeApply(t: Ident, targ), dims) if not TypeErasure.isGenericArrayArg(targ.head.tpe) and not cs.isDerivedValueClass:
                expand(targ.head.tpe, dims)
            case Apply(TypeApply(t: Select, targ), dims) if not TypeErasure.isGenericArrayArg(targ.head.tpe) and not cs.isDerivedValueClass:
                Block(t.qualifier :: Nil, expand(targ.head.tpe, dims))
            case _: tree
        else: tree

object ArrayConstructors:
    val name: String = "arrayConstructors"
    val description: String = "intercept creation of (non-generic) arrays and intrinsify"
