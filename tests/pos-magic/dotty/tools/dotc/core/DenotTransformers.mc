# package dotty.tools.dotc
# package core
from .Periods import *
from .SymDenotations import *
from .Contexts import *
from .Types import *
from .Symbols import *
from .Denotations import *
from .Phases import *

object DenotTransformers:
    #[* A transformer group contains a sequence of transformers,
     *  ordered by the phase where they apply. Transformers are added
     *  to a group via `install`.
    ]#

    trait DenotTransformer extends Phase:
        """ A transformer transforms denotations at a given phase"""
        open def lastPhaseId(using Context): Int = ctx.base.nextDenotTransformerId(id + 1)
        """ The last phase during which the transformed denotations are valid"""

        open def validFor(using Context): Period =
            """ The validity period of the transformed denotations in the given context"""
            Period(ctx.runId, id + 1, lastPhaseId)

        def transform(ref: SingleDenotation)(using Context): SingleDenotation
        """ The transformation method"""

        override open def isRunnable(using Context) = super.isRunnable and not ctx.usedBestEffortTasty

    trait InfoTransformer extends DenotTransformer:
        """ A transformer that only transforms the info field of denotations"""
        def transformInfo(tp: Type, sym: Symbol)(using Context): Type

        open def transform(ref: SingleDenotation)(using Context): SingleDenotation =
            sym = ref.symbol
            if (sym.exists and not infoMayChange(sym)): ref
            else:
                info1 = transformInfo(ref.info, ref.symbol)
                if (info1 `eq` ref.info): ref
                else:
                    match ref:
                    case (ref: SymDenotation): ref.copySymDenotation(info = info1).copyCaches(ref, ctx.phase.next)
                    case _: ref.derivedSingleDenotation(ref.symbol, info1)

        #[protected]# open def infoMayChange(sym: Symbol)(using Context): Boolean = True
        """ Denotations with a symbol where `infoMayChange` is false are guaranteed to be
            unaffected by this transform, so `transformInfo` need not be run. This
            can save time, and more importantly, can help avoid forcing symbol completers.
        """

    trait SymTransformer extends DenotTransformer:
        """ A transformer that only transforms SymDenotations.
            Note: Infos of non-sym denotations are left as is. So the transformer should
            be used before erasure only if this is not a problem. After erasure, all
            denotations are SymDenotations, so SymTransformers can be used freely.
        """
        def transformSym(sym: SymDenotation)(using Context): SymDenotation

        open def transform(ref: SingleDenotation)(using Context): SingleDenotation =
            match ref:
            case (ref: SymDenotation): transformSym(ref)
            case _: ref

    trait IdentityDenotTransformer extends DenotTransformer:
        """ A `DenotTransformer` trait that has the identity as its `transform` method.
            You might want to inherit from this trait so that new denotations can be
            installed using `installAfter` and `enteredAfter` at the end of the phase.
        """
        open def transform(ref: SingleDenotation)(using Context): SingleDenotation = ref
