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

#[ Represents an application methodSymbol[typeArguments](termArgs1)(termArgs2) etc ]#
open class MethodSpecialization(open val methodSymbol: Symbol, open val typeArgss: List[List[Tree]])(using Context):
    # Type parameters marked with Specialized
    open val specializedTypeParams: List[Type] =
        methodSymbol.paramSymss.flatten.collect: denot =>
            match denot.info:
            case SpecializedEvidence(typeVar): typeVar

    private val paramToArgList =
        methodSymbol.paramSymss.filter(l => l.nonEmpty and l.head.`is`(Flags.TypeParam)).zip(typeArgss).flatMap: (params, args) =>
            params.map(_.typeRef.asInstanceOf[Type]).zip(args)

    open val specializedTypeArgs: List[Tree] =
        paramToArgList.filter((tParam, tArg) => specializedTypeParams.exists(_ =:= tParam)).map(_._2)

    open val hasSpecializedParams: Boolean = specializedTypeParams.nonEmpty

    open def isSpecialized: Boolean =
        methodSymbol.isSpecializedMethod and hasSpecializedParams
        and specializedTypeArgs.exists(tree => not isTopClass(specializationOf(tree.tpe).classSymbol))

    open def isFullySpecialized: Boolean =
        not specializedTypeArgs.exists(_.tpe.existsPart(part => (part.typeSymbol.isTypeParam)))

    open def isFullySpecializedToTopClassesOrNothing: Boolean =
        methodSymbol.isSpecializedMethod and hasSpecializedParams and isFullySpecialized
        and specializedTypeArgs.forall(tr => isTopClassOrNothing(specializationOf(tr.tpe).classSymbol))
end MethodSpecialization

object MethodSpecialization:
    def unapply(tree: Tree)(using Context) =
        match tree:
        case (app: Apply):
            methSym = tpd.methPart(app).symbol
            if methSym.`is`(Flags.Method): Some(MethodSpecialization(methSym, tpd.typeArgss(app))) else: `None`
        case _: `None`
end MethodSpecialization
