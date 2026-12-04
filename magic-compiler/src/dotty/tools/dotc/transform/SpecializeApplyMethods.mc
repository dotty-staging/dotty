# package dotty.tools.dotc
# package transform
from .ast.Trees import *
from .ast import tpd
from .core import *
from .Contexts import *
from .Types import *
from .Decorators import *
from .Symbols import *
from .DenotTransformers import *
from .SymDenotations import *
from .Scopes import *
from .StdNames import *
from .NameOps import *
from .Names import *
from .MegaPhase import MiniPhase
from .config import Feature
from scala.collection import mutable

open class SpecializeApplyMethods extends MiniPhase, InfoTransformer:
    """ This phase synthesizes specialized methods for FunctionN, this is done
        since there are no scala signatures in the bytecode for the specialized
        methods.

        We know which specializations exist for the different arities, therefore we
        can hardcode them. This should, however be removed once we're using a
        different standard library.
    """
    from .ast.tpd import cpy as _, *
    override open def phaseName: String = SpecializeApplyMethods.name
    override open def description: String = SpecializeApplyMethods.description

    private def specApplySymbol(sym: Symbol, args: List[Type], ret: Type)(using Context): Symbol =
        name = nme.apply.specializedFunction(ret, args)
        # Create the symbol at the next phase, so that it is a valid member of the
        # corresponding function for all valid periods of its SymDenotations.
        # Otherwise, the valid period will offset by 1, which causes a stale symbol
        # in compiling stdlib.
        atNextPhase(newSymbol(sym, name, Flags.Method, MethodType(args, ret)))

    private inline def specFun0(inline op: Type => Unit)(using Context): Unit =
        for r in defn.Function0SpecializedReturnTypes: op(r)

    private inline def specFun1(inline op: (Type, Type) => Unit)(using Context): Unit =
        for r in defn.Function1SpecializedReturnTypes:
            for t1 in defn.Function1SpecializedParamTypes: op(t1, r)

    private inline def specFun2(inline op: (Type, Type, Type) => Unit)(using Context): Unit =
        for r in defn.Function2SpecializedReturnTypes:
            for t1 in defn.Function2SpecializedParamTypes:
                for t2 in defn.Function2SpecializedParamTypes: op(t1, t2, r)

    override open def infoMayChange(sym: Symbol)(using Context) =
        sym == defn.Function0 or sym == defn.Function1 or sym == defn.Function2

    override open def transformInfo(tp: Type, sym: Symbol)(using Context) =
        """ Add symbols for specialized methods to FunctionN"""
        match tp:
        case (tp: ClassInfo):
            if sym == defn.Function0:
                scope = tp.decls.cloneScope
                specFun0(r => scope.enter(specApplySymbol(sym, Nil, r)))
                tp.derivedClassInfo(decls = scope)
            else if sym == defn.Function1:
                scope = tp.decls.cloneScope
                specFun1((t1, r) => scope.enter(specApplySymbol(sym, t1 :: Nil, r)))
                tp.derivedClassInfo(decls = scope)
            else if sym == defn.Function2:
                scope = tp.decls.cloneScope
                specFun2((t1, t2, r) => scope.enter(specApplySymbol(sym, t1 :: t2 :: Nil, r)))
                tp.derivedClassInfo(decls = scope)
            else: tp
        case _: tp

    override open def transformTemplate(tree: Template)(using Context) =
        """ Create bridge methods for FunctionN with specialized applys"""
        cls = tree.symbol.owner.asClass

        def synthesizeApply(names: List[TermName]): Tree =
            applyBuf = new mutable.ListBuffer[DefDef]
            names.foreach: name =>
                applySym = cls.info.decls.lookup(name)

                ddef =
                    DefDef(
                        applySym.asTerm,
                        vparamss => This(cls).select(nme.apply).appliedToArgss(vparamss).ensureConforms(applySym.info.finalResultType)
                    )

                applyBuf += ddef
            cpy.Template(tree)(body = tree.body ++ applyBuf)

        if cls == defn.Function0: synthesizeApply(defn.Function0SpecializedApplyNames)
        else if cls == defn.Function1: synthesizeApply(defn.Function1SpecializedApplyNames)
        else if cls == defn.Function2: synthesizeApply(defn.Function2SpecializedApplyNames)
        else: tree

object SpecializeApplyMethods:
    val name: String = "specializeApplyMethods"
    val description: String = "adds specialized methods to FunctionN"
