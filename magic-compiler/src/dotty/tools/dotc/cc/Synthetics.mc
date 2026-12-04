# package dotty.tools
# package dotc
# package cc
from .Capability import Capabilities
from .CaptureOps import FunctionOrMethod, captureSet, capturing, derivedFunctionOrMethod, stripCapturing
from .core import *
from .Symbols import *
from .SymDenotations import *
from .Contexts import *
from .Flags import *
from .Types import *
from .Decorators import *
from .StdNames import nme
from .Names import Name
from .NameKinds import DefaultGetterName
from .config.Printers import capt
from .Capabilities import *

object Synthetics:
    """ Classification and transformation methods for function methods and
        synthetic case class methods that need to be treated specially.
        In particular, compute capturing types for some of these methods which
        have inferred (result-)types that need to be established under separate
        compilation.
    """
    def isSyntheticCopyMethod(sym: SymDenotation)(using Context) =
        sym.name == nme.copy and sym.`is`(Synthetic) and sym.owner.isClass and sym.owner.`is`(Case)

    def isSyntheticCompanionMethod(sym: SymDenotation, names: *Name)(using Context): Boolean =
        names.contains(sym.name) and sym.`is`(Synthetic) and sym.owner.`is`(Module)
        and sym.owner.companionClass.`is`(Case)

    private def isSyntheticCopyDefaultGetterMethod(sym: SymDenotation)(using Context) =
        match sym.name:
        case DefaultGetterName(nme.copy, _):
            sym.`is`(Synthetic) and sym.owner.isClass and sym.owner.`is`(Case)
        case _: False

    private val functionCombinatorNames = Set[Name](nme.andThen, nme.compose, nme.curried, nme.tupled)

    def needsTransform(symd: SymDenotation)(using Context): Boolean =
        """ Is `sym` a synthetic apply, copy, or copy default getter method?
            The types of these symbols are transformed in a special way without
            looking at the definitions's RHS
        """
        isSyntheticCompanionMethod(symd, nme.unapply, nme.fromProduct) or isSyntheticCopyDefaultGetterMethod(symd) or (symd.symbol `eq` defn.Object_eq) or (symd.symbol `eq` defn.Object_ne)
        or defn.isFunctionClass(symd.owner) and functionCombinatorNames.contains(symd.name)

    def isExcluded(sym: Symbol)(using Context): Boolean =
        """ Method is excluded from regular capture checking.
            Excluded are synthetic class members
             - that override a synthesized case class symbol, or
             - the fromProduct method, or
             - members transformed specially as indicated by `needsTransform`.
        """
        sym.`is`(Synthetic) and sym.owner.isClass
        and (defn.caseClassSynthesized.exists(ccsym => sym.overriddenSymbol(ccsym.owner.asClass) == ccsym) or isSyntheticCompanionMethod(sym, nme.fromProduct) or needsTransform(sym))

    def transform(symd: SymDenotation, info: Type)(using Context): SymDenotation =
        """ Transform the type of a method either to its type under capture checking
            or back to its previous type.
            @param  symd The method to transform @pre needsTransform(sym) must hold.
            @param  info The possibly already mapped info of sym
        """
        def transformDefaultGetterCaptures(info: Type, owner: Symbol, idx: Int)(using Context): Type =
            """ Add capture information to the type of the default getter of a case class copy method"""
            match info:
            case (info: MethodOrPoly):
                info.derivedLambdaType(resType = transformDefaultGetterCaptures(info.resType, owner, idx))
            case (info: ExprType):
                info.derivedExprType(transformDefaultGetterCaptures(info.resType, owner, idx))
            case CapturingType(parent, _): transformDefaultGetterCaptures(parent, owner, idx)
            case AnnotatedType(parent, annot) as info:
                info.derivedAnnotatedType(transformDefaultGetterCaptures(parent, owner, idx), annot)
            case _ if idx < owner.asClass.paramGetters.length:
                param = owner.asClass.paramGetters(idx)
                pinfo = param.info
                atPhase(ctx.phase.next):
                    if pinfo.captureSet.isAlwaysEmpty: info
                    else: CapturingType(pinfo.stripCapturing, CaptureSet(param.termRef))
            case _: info

        def transformUnapplyCaptures(info: Type)(using Context): Type =
            """ Augment an unapply of type `(x: C): D` to `(x: C^{any}): x.type`
                and an unapply of type `(consume x: C): D` to `(consume x: C^{any}): D^{any}`
            """
            match info:
            case (info: MethodType):
                val paramInfo :: Nil = info.paramInfos.runtimeChecked
                newParamInfo = CapturingType(paramInfo, CaptureSet.universal)
                trackedParam = info.paramRefs.head

                def newResult(tp: Type): Type =
                    match tp:
                    case (tp: MethodOrPoly): tp.derivedLambdaType(resType = newResult(tp.resType))
                    case _:
                        if paramInfo.hasAnnotation(defn.ConsumeAnnot): CapturingType(tp, CaptureSet.universal)
                        else: trackedParam

                info.derivedLambdaType(paramInfos = newParamInfo :: Nil, resType = newResult(info.resType)).showing(
                    i"augment unapply type {info} to {result}",
                    capt
                )
            case (info: PolyType): info.derivedLambdaType(resType = transformUnapplyCaptures(info.resType))

        def transformFromProductCaptures(info: Type) =
            """ fromProduct(x: Product): this.MirroredMonoType^"""
            val (mt: MethodType) = info.runtimeChecked
            mt.derivedLambdaType(resType = CapturingType(mt.resType, CaptureSet.universal))

        def transformComposeCaptures(info: Type, owner: Symbol) =
            val (pt: PolyType) = info.runtimeChecked
            val (mt: MethodType) = pt.resType.runtimeChecked
            val (enclThis: ThisType) = owner.thisType.runtimeChecked
            paramCaptures = CaptureSet(enclThis, GlobalAny)
            pt.derivedLambdaType(resType = MethodType(mt.paramNames)(
                mt1 => mt.paramInfos.map(_.capturing(paramCaptures)),
                mt1 => CapturingType(mt.resType, CaptureSet(enclThis, mt1.paramRefs.head))
            ))

        def transformCurriedTupledCaptures(info: Type, owner: Symbol) =
            val (et: ExprType) = info.runtimeChecked
            val (enclThis: ThisType) = owner.thisType.runtimeChecked

            def mapFinalResult(tp: Type, f: Type => Type): Type =
                match tp:
                case FunctionOrMethod(args, res): tp.derivedFunctionOrMethod(args, mapFinalResult(res, f))
                case _: f(tp)

            ExprType(mapFinalResult(et.resType, CapturingType(_, CaptureSet(enclThis))))

        def transformCompareCaptures =
            val (enclThis: ThisType) = symd.owner.thisType.runtimeChecked
            MethodType(defn.ObjectType.capturing(CaptureSet(GlobalAny, enclThis)) :: Nil, defn.BooleanType)

        symd.copySymDenotation(info = match symd.name:
            case DefaultGetterName(nme.copy, n): transformDefaultGetterCaptures(info, symd.owner, n)
            case nme.unapply: transformUnapplyCaptures(info)
            case nme.fromProduct: transformFromProductCaptures(info)
            case nme.andThen | nme.compose: transformComposeCaptures(info, symd.owner)
            case nme.curried | nme.tupled: transformCurriedTupledCaptures(info, symd.owner)
            case n if n == nme.eq or n == nme.ne: transformCompareCaptures
        )
    end transform
end Synthetics
