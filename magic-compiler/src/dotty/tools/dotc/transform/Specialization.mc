# package dotty.tools.dotc.transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Decorators import i
from .dotty.tools.dotc.core.Decorators import className
from .dotty.tools.dotc.core.Symbols import Symbol, ClassSymbol, newNormalizedClassSymbol
from .dotty.tools.dotc import CompilationUnit
from .dotty.tools.dotc.core.StdNames import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core import Flags
from .dotty.tools.dotc.core.Symbols import newClassSymbol
from scala.Function import const
from .dotty.tools.dotc.core.Names import TypeName
from .dotty.tools.dotc.core.Symbols import TypeSymbol
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.ast import untpd
from .dotty.tools.dotc.core.Symbols import defn
from .dotty.tools.dotc.core.Flags import EmptyFlags
from .dotty.tools.dotc.ast import TreeTypeMap
from .dotty.tools.dotc.core.Scopes import EmptyScope
from .dotty.tools.dotc.core.StdNames.str import SPECIALIZED_TRAIT_SUFFIX
from .dotty.tools.dotc.core.Names import Name
from .tpd import *
from scala.collection import mutable
from scala.annotation import unspecialized
from .dotty.tools.dotc.typer import Synthesizer
from .dotty.tools.dotc.core import NameKinds
from .dotty.tools.dotc.core.Flags import GivenOrImplicit
from .dotty.tools.dotc.core.NameKinds import ContextBoundParamName
from .dotty.tools.dotc.core.NameKinds import FlatName
from .dotty.tools.dotc.inlines import Inlines
from .dotty.tools.dotc.util.Spans import Span
from .dotty.tools.dotc import report
from .dotty.tools.dotc.core.Flags import InlineTrait
from .dotty.tools.dotc.core.Annotations import Annotation
from .dotty.tools.dotc.core.Constants import Constant
from .dotty.tools.dotc.util import SrcPos
from .dotty.tools.dotc.core.Decorators import nestedMap
from .dotty.tools.dotc.core.NameOps import expandedName
from .dotty.tools.dotc.core.DenotTransformers import DenotTransformer
from .dotty.tools.dotc.core.Denotations import SingleDenotation
from .dotty.tools.dotc.core.Flags import InlineMethod
from .dotty.tools.dotc.core.DenotTransformers import IdentityDenotTransformer
from .dotty.tools.dotc.core.Names import TermName
from .dotty.tools.dotc.util.Spans import spanCoord
from .dotty.tools.dotc.util.Spans import NoSpan
from .dotty.tools.dotc.transform.DesugarSpecializedTraits import specializationOf
from .dotty.tools.dotc.transform.DesugarSpecializedTraits import isTopClass
from .dotty.tools.dotc.reporting.messages import VarianceInSpecializedTraitsLimitation
from .dotty.tools.dotc.transform.DesugarSpecializedTraits import isTopClassOrNothing
from .dotty.tools.dotc.inlines.Inlines import InlineTraitState
from .dotty.tools.dotc.core.Decorators import em

#[ Represents an application traitSymbol[typeArguments] ]#
open class Specialization(open val symbol: Symbol, open val args: List[Type], open val span: Span)(using Context):
    private val paramToArgList = symbol.typeParams.map(_.typeRef).zip(args)
    # Type parameters marked with Specialized
    open val specializedTypeParams: List[Type] = Specialization.classSpecializedTypeParams(symbol)

    # Type parameters not marked with Specialized
    open val unspecializedTypeParams: List[Type] =
        paramToArgList.filterNot((tParam, tArg) => specializedTypeParams.exists(_ =:= tParam)).map(_._1)

    # Type arguments provided to parameters that are marked with Specialized at their definition
    open val specializedTypeArgs: List[Type] =
        paramToArgList.filter((tParam, tArg) => specializedTypeParams.exists(_ =:= tParam)).map(_._2)

    # Type arguments provided to parameters that are not marked with Specialized at their definition
    open val unspecializedTypeArgs: List[Type] =
        paramToArgList.filterNot((tParam, tArg) => specializedTypeParams.exists(_ =:= tParam)).map(_._2)

    open val specializedTypeParamsToTypeArgumentsMap: Map[Type, Type] =
        paramToArgList.toMap.filter((k, v) => specializedTypeParams.exists(_ =:= k)).map:
            case (param, arg): (param, specializationOf(arg))

    open val specialization: List[Type] =
        symbol.typeParams.map(_.typeRef).map: param =>
            specializedTypeParamsToTypeArgumentsMap.applyOrElse(param, _ => param)

    open val hasSpecializedParams: Boolean = specializedTypeParams.nonEmpty

    open def constructorTypeParams: List[Type] =
        symbol.primaryConstructor.rawParamss.head.map(_.typeRef)

    open def unspecializedConstructorParams: List[Symbol] =
        symbol.primaryConstructor.rawParamss.head.zip(symbol.typeParams).filterNot((constrParam, typeParam) => specializedTypeParams.exists(_ =:= typeParam.typeRef)).map: (constrParam, typeParam) =>
            constrParam

    open def specializedConstructorParamToArgumentTypeMap: Map[Type, Type] =
        symbol.primaryConstructor.rawParamss.head.map(_.typeRef).zip(paramToArgList).filter((constrParam, paramArg) => specializedTypeParams.exists(_ =:= paramArg._1)).map((constrParam, paramArg) => (constrParam, specializationOf(paramArg._2))).toMap

    open def mapTypeArguments(specialize: Type => Type, nonspecialized: List[Type]): List[Type] =
        val (result, _) =
            paramToArgList.foldLeft(Vector.empty[Type], nonspecialized):
                case ((accumulator, defaults), (param, arg)):
                    if specializedTypeParams.exists(_ =:= param): (accumulator :+ specialize(arg), defaults)
                    else:
                        match defaults:
                        case head :: next: (accumulator :+ head, next)
                        case Nil: (accumulator, Nil)
        result.toList

    #[ If inline trait Foo[T: Specialized] has a method taking another Foo[T] there's no point specializing the reference
       since the resulting sp$T$ would be the same as the starting trait. Also A[Object] specializes to A. ]#
    open def isSpecialized: Boolean =
        hasSpecializedParams
        and specializedTypeArgs.forall(tpe => not isTopClassOrNothing(specializationOf(tpe).classSymbol))

    # Only works before erasure.
    open def isFullySpecialized: Boolean =
        not specializedTypeArgs.exists(_.existsPart(part => (part.typeSymbol.isTypeParam)))

    open def isFullySpecializedToTopClassesOrNothing: Boolean =
        hasSpecializedParams and isFullySpecialized
        and specializedTypeArgs.forall(tpe => isTopClassOrNothing(specializationOf(tpe).classSymbol))

    # TODO: Do we want to compress this more by adopting e.g. specializedTypeNames from scala 2?
    # Using the exact Scala 2 naming scheme might be tricky since we currently check if "$$sp$" is contained within
    # the name in order to figure out if it is a Scala 3 specialization specialized trait interface,
    # therefore we need to avoid name conflicts.
    # However we could keep our existing scheme but use Scala 2 specialization naming scheme for the typenames
    # after the separator e.g. I instead of scala.Int.
    # That is probably worth doing from a compression standpoint.
    # Alternatively to avoid the conflict we can create our own  NameKind for scala 3 specialized names and
    # then use the presence of that to determine if a symbol comes from scala 3 specialization.
    open def canonicalName(tp: Type)(using Context): String =
        match tp.dealias:
        case AppliedType(tycon, args): canonicalName(tycon) + args.map(canonicalName).mkString("$_$")
        case other: other.typeSymbol.fullName.toString.replace(c'.', c'$')

    open def getTypeMap(using Context) =
        new TypeMap:
            override def apply(tp: Type): Type =
                specializedTypeParamsToTypeArgumentsMap.applyOrElse(tp, mapOver)

    open def generateName(suffix: String)(using Context) =
        className = (symbol.name ++ suffix ++ "$").asTypeName

        args =
            specializedTypeArgs.map(tpe => canonicalName(specializationOf(tpe))).mkString:
                str.SPECIALIZED_TRAIT_TYPE_SEP

        name = className ++ args
        if symbol.owner.`is`(Flags.Package): name
        else: FlatName(symbol.owner.flatName.toTermName, name.toTermName).toSimpleName.toTypeName

    open def newImplementationClassName(using Context): TypeName =
        if isFullySpecializedToTopClassesOrNothing:
            (symbol.name ++ str.SPECIALIZED_TRAIT_IMPL_SUFFIX).asTypeName
        else: generateName(str.SPECIALIZED_TRAIT_IMPL_SUFFIX)

    open def newSpecializedTraitName(using Context): TypeName =
        generateName(str.SPECIALIZED_TRAIT_SUFFIX)

    # We only care about the specialized arguments for equality;
    # a specialization of Vec[A: Specialized, B] with B = Int and one with B = String
    # can be considered to be the same as they use the same specialized trait
    override open def equals(obj: Any): Boolean =
        match obj:
        case (obj: Specialization):
            obj.symbol == symbol
            and specializedTypeArgs.zip(obj.specializedTypeArgs).forall((a1, a2) => specializationOf(a1) == specializationOf(a2))
        case _: False

    override open def hashCode(): Int =
        (symbol, specializedTypeArgs.map(tpe => specializationOf(tpe))).hashCode()

    override open def toString(): String = s"Specialization({symbol}, {args}, {span})"
end Specialization

object Specialization:
    def unapply(typeSpan: (Type, Span))(using Context): Option[Specialization] =
        match typeSpan:
        case (AppliedType(tycon: Type, args: List[Type]), span) if isSpecializationCandidate(tycon.typeSymbol):
            Some(Specialization(tycon.typeSymbol, args, span))
        case _: `None`

    def unapply(tpt: Tree)(using Context): Option[Specialization] =
        match tpt:
        case (tpt: AppliedTypeTree): Specialization.unapply(tpt.tpe, tpt.span)
        case (t: TypeTree): Specialization.unapply(t.tpe, t.span)
        case _: `None`

    def unapply(tpe: Type)(using Context): Option[Specialization] = unapply(tpe, NoSpan)

    def classSpecializedTypeParams(classSym: Symbol)(using Context): List[Type] =
        if not classSym.isClass or classSym.`is`(Flags.JavaDefined): List.empty
        else:
            classSym.unforcedDecls.implicitDecls.collect:
                _.info.matchWith:
                    case SpecializedEvidence(typeVar): typeVar

    def methodSpecializedTypeParams(methodSym: Symbol)(using Context): List[Type] =
        methodSym.paramSymss.flatten.collect: denot =>
            match denot.info:
            case SpecializedEvidence(typeVar): typeVar

    def anonymousClassIsSpecialized(tree: Tree)(using Context) =
        match tree:
        case TypeDef(anon, Template(_, parentCalls: List[Tree], _, _)):
            match parentCalls:
            case _ :+ Apply(Apply(t, ctorArgs), ev):
                #[ extends Object, parents of spec trait, spec trait ]# Specialization.unapply(t.tpe.resultType.resultType, t.span).map(_.hasSpecializedParams).nonEmpty
            case _: False
        case _: False

    def isSpecializationCandidate(sym: Symbol)(using Context) =
        isSpecializedTrait(sym) or isSpecializedTrait(sym.info.firstParent.typeSymbol)

    def isSpecializedTrait(sym: Symbol)(using Context) =
        sym.isClass and sym.isAllOf(InlineTrait) and classSpecializedTypeParams(sym).nonEmpty

    def isSpecializedMethod(sym: Symbol)(using Context) =
        not sym.`is`(Flags.JavaDefined) and sym.isAllOf(InlineMethod)
        and methodSpecializedTypeParams(sym).nonEmpty

    def traitParamIsSpecialized(traitSym: Symbol, tParam: Symbol)(using Context) =
        classSpecializedTypeParams(traitSym).exists(tp => tp.typeSymbol `eq` tParam)
end Specialization
