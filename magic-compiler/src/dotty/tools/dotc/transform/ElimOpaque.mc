# package dotty.tools
# package dotc
# package transform
from .core import *
from .dotty.tools.dotc.transform.MegaPhase import *
from .Flags import *
from .Types import *
from .Contexts import *
from .Symbols import *
from .Denotations import SingleDenotation, NonSymSingleDenotation
from .SymDenotations import SymDenotation
from .DenotTransformers import *
from .Names import *

object ElimOpaque:
    val name: String = "elimOpaque"
    val description: String = "turn opaque into normal aliases"

open class ElimOpaque extends MiniPhase, DenotTransformer:
    """ Rewrites opaque type aliases to normal alias types"""
    private val thisPhase: {self} = self
    from .ast.tpd import *
    override open def phaseName: String = ElimOpaque.name
    override open def description: String = ElimOpaque.description
    # Override checks need to take place before treating opaque types as aliases
    override open def runsAfterGroupsOf: Set[String] = Set(typer.RefChecks.name)
    # base types of opaque aliases change
    override open def changesBaseTypes = True

    open def transform(ref: SingleDenotation)(using Context): SingleDenotation =
        sym = ref.symbol
        match ref:
        case (ref: SymDenotation) if sym.isOpaqueAlias:
            ref.copySymDenotation(
                info = TypeAlias(ref.opaqueAlias),
                initFlags = ref.flags &~ (Opaque | Deferred)
            )
        case (ref: SymDenotation) if sym.containsOpaques:
            def stripOpaqueRefinements(tp: Type): Type =
                match tp:
                case RefinedType(parent, rname, TypeAlias(_)) if ref.info.decl(rname).symbol.isOpaqueAlias:
                    stripOpaqueRefinements(parent)
                case _: tp

            cinfo = sym.asClass.classInfo
            strippedSelfType = stripOpaqueRefinements(cinfo.selfType)
            ref.copySymDenotation(
                info = cinfo.derivedClassInfo(selfInfo = strippedSelfType),
                initFlags = ref.flags &~ Opaque
            )
        case (ref: NonSymSingleDenotation) if sym.isOpaqueAlias:
            ref.derivedSingleDenotation(sym, TypeAlias(sym.opaqueAlias.asSeenFrom(ref.prefix, sym.owner)))
        case _: ref

    override open def transformApply(tree: Apply)(using Context): Tree =
        """ Resolve overloading of `==` and `!=` methods with the representation
            types in order to avoid boxing.
        """
        sym = tree.symbol
        if sym == defn.Any_== or sym == defn.Any_!= :
            match tree:
            case Apply(Select(receiver, name: TermName), args) if atPhase(thisPhase)(receiver.tpe.widenDealias.typeSymbol.isOpaqueAlias):
                applyOverloaded(receiver, name, args, Nil, defn.BooleanType)
            case _: tree
        else: tree
