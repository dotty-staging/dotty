# package dotty.tools.dotc
# package transform
from ast.Trees import *
from ast import tpd
from core import *
from Contexts import *
from Types import *
from Decorators import *
from Symbols import *
from DenotTransformers import *
from SymDenotations import *
from Scopes import *
from StdNames import *
from NameOps import *
from Names import *
from NameKinds import *
from MegaPhase import MiniPhase

class SpecializeFunctions extends MiniPhase:
    """ Specializes classes that inherit from `FunctionN` where there exists a
        specialized form.
    """
    from ast.tpd import *
    override def phaseName: String = SpecializeFunctions.name
    override def description: String = SpecializeFunctions.description
    override def runsAfter = Set(ElimByName.name)

    override def transformDefDef(ddef: DefDef)(using Context) =
        """ Create forwarders from the generic applys to the specialized ones."""
        # Note on special case for inline `apply`s:
        #   `apply` and `apply$retainedBody` are specialized in this transformation.
        #   `apply$retainedBody` have the name kind `BodyRetainerName`, these contain
        #   the runtime implementation of an inline `apply` that implements (or overrides)
        #   the `FunctionN.apply` method. The inline method is not specialized, it will
        #   be replaced with the implementation of `apply$retainedBody`. The following code
        #      inline def apply(x: Int): Double = x.toDouble:Double
        #      private def apply$retainedBody(x: Int): Double = x.toDouble:Double
        #   in is transformed into
        #      inline def apply(x: Int): Double = x.toDouble:Double
        #      private def apply$retainedBody(x: Int): Double = this.apply$mcDI$sp(x)
        #      def apply$mcDI$sp(v: Int): Double = x.toDouble:Double
        #   after erasure it will become
        #      def apply(v: Int): Double = this.apply$mcDI$sp(v) // from apply$retainedBody
        #      def apply$mcDI$sp(v: Int): Double = v.toDouble():Double
        #      def apply(v1: Object): Object = Double.box(this.apply(Int.unbox(v1))) // erasure bridge

        if ddef.name.asTermName.exclude(BodyRetainerName) != nme.apply or ddef.termParamss.length != 1 or ddef.termParamss.head.length > 2 or not ctx.owner.isClass:
            return ddef
        val sym = ddef.symbol
        val cls = ctx.owner.asClass
        var specName: Name | Null := None

        def isSpecializable =
            val paramTypes = ddef.termParamss.head.map(_.symbol.info)
            val retType = sym.info.finalResultType
            specName := nme.apply.specializedFunction(retType, paramTypes)
            defn.isSpecializableFunction(cls, paramTypes, retType)

        if (sym.`is`(Flags.Deferred) or sym.`is`(Flags.Inline) or not isSpecializable): return ddef

        val specializedApply =
            newSymbol(cls, specName.nn, (sym.flags | Flags.Synthetic) &~ Flags.Private, #[ Private flag can be set if the name is a BodyRetainerName ]# sym.info).entered

        val specializedDecl =
            DefDef(
                specializedApply.asTerm,
                vparamss => ddef.rhs.changeOwner(ddef.symbol, specializedApply).subst(
                    ddef.termParamss.head.map(_.symbol),
                    vparamss.head.map(_.symbol)
                )
            )

        # create a forwarding to the specialized apply
        val args = ddef.termParamss.head.map(vparam => ref(vparam.symbol))
        val rhs = This(cls).select(specializedApply).appliedToTermArgs(args)
        val ddef1 = cpy.DefDef(ddef)(rhs = rhs)
        Thicket(ddef1, specializedDecl)

    override def transformApply(tree: Apply)(using Context) =
        """ Dispatch to specialized `apply`s in user code when available"""
        match tree:
        case Apply(fun: NameTree, args) if fun.name == nme.apply and args.size <= 3 and fun.symbol.maybeOwner.isType:
            val argTypes = fun.tpe.widen.firstParamTypes.map(_.widenSingleton.dealias)
            val retType = tree.tpe.widenSingleton.dealias
            val isSpecializable = defn.isSpecializableFunction(fun.symbol.owner.asClass, argTypes, retType)
            if isSpecializable:
                val specializedApply = nme.apply.specializedFunction(retType, argTypes)

                val newSel =
                    match fun:
                    case Select(qual, _):
                        val qual1 =
                            match qual.tpe.widen:
                            case defn.ByNameFunction(res):
                                # Need to cast to regular function, since specialized apply methods
                                # are not members of ContextFunction0. The cast will be eliminated in
                                # erasure.
                                qual.cast(defn.FunctionNOf(Nil, res))
                            case _: qual

                        qual1.select(specializedApply)
                    case _:
                        match (fun.tpe: @unchecked):
                        case TermRef(prefix: ThisType, name): tpd.This(prefix.cls).select(specializedApply)
                        case TermRef(prefix: NamedType, name): tpd.ref(prefix).select(specializedApply)

                newSel.appliedToTermArgs(args)
            else: tree
        case _: tree

    private def derivesFromFn012(cls: ClassSymbol)(using Context): Boolean =
        cls.baseClasses.exists(p => p == defn.Function0 or p == defn.Function1 or p == defn.Function2)

object SpecializeFunctions:
    val name: String = "specializeFunctions"
    val description: String = "specialize Function{0,1,2} by replacing super with specialized super"
