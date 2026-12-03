# package dotty.tools.dotc
# package transform
from .ast import Trees, tpd
from .core import *
from .core.Decorators import *
from .MegaPhase import *
from .Phases import Phase
from .Types import *
from .Contexts import *
from .Constants import *
from .Names import *
from .NameOps import *
from .Flags import *
from .DenotTransformers import *
from .SymDenotations import *
from .Symbols import *
from .StdNames import *
from .Annotations import *
from .Trees import *
from .Scopes import *
from .Denotations import *
from .TypeErasure import ErasedValueType
from .ValueClasses import *

open class ElimPolyFunction extends MiniPhase, DenotTransformer:
    """ This phase rewrite PolyFunction subclasses to FunctionN subclasses

            class Foo extends PolyFunction {
                def apply(x_1: P_1, ..., x_N: P_N): R = rhs
            }
         becomes:
            class Foo extends FunctionN {
                def apply(x_1: P_1, ..., x_N: P_N): R = rhs
            }
    """
    from .tpd import cpy as _, *
    override open def phaseName: String = ElimPolyFunction.name
    override open def description: String = ElimPolyFunction.description
    override open def runsAfter = Set(Erasure.name)
    override open def changesParents: Boolean = True  # Replaces PolyFunction by FunctionN

    override open def transform(ref: SingleDenotation)(using Context) =
        match ref:
        case (ref: ClassDenotation) if ref.symbol != defn.PolyFunctionClass and ref.derivesFrom(defn.PolyFunctionClass):
            cinfo = ref.classInfo
            newParent = functionTypeOfPoly(cinfo)

            newParents =
                cinfo.declaredParents.map: parent =>
                    if (parent.typeSymbol == defn.PolyFunctionClass): newParent else: parent

            ref.copySymDenotation(info = cinfo.derivedClassInfo(declaredParents = newParents))
        case _: ref

    open def functionTypeOfPoly(cinfo: ClassInfo)(using Context): Type =
        applyMeth = cinfo.decls.lookup(nme.apply).info
        arity = applyMeth.paramNamess.head.length
        defn.FunctionType(arity)

    override open def transformTemplate(tree: Template)(using Context): Tree =
        newParents =
            tree.parents.mapconserve: parent =>
                if (parent.tpe.typeSymbol == defn.PolyFunctionClass):
                    cinfo = tree.symbol.owner.asClass.classInfo
                    tpd.TypeTree(functionTypeOfPoly(cinfo))
                else: parent

        cpy.Template(tree)(parents = newParents)

object ElimPolyFunction:
    val name: String = "elimPolyFunction"
    val description: String = "rewrite PolyFunction subclasses to FunctionN subclasses"
