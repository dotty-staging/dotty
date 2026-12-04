# package dotty.tools
# package dotc
# package core
from .Types import *
from .Contexts import *
from .Symbols import *
from .SymDenotations import LazyType
from .Decorators import *
from .util.Stats import *
from .config.Feature import sourceVersion
from .Names import *
from .StdNames import nme
from .Flags import Module, Provisional
from .dotty.tools.dotc.config import Config

object TypeApplications:
    type TypeParamInfo = ParamInfo.Of[TypeName]

    private def underlyingMatchAlias(tr: TypeRef)(using Context): Type =
        """ If `tr` is an alias that expands - possibly through further alias
            applications - to a match type, the underlying match-alias `TypeRef`;
            otherwise `NoType`. E.g. `Decode` -> `Decode`,
            `type DecodeAlias = Decode[S]` -> `Decode`,
            `type IAnyType[T] = Tuple.Fold[T, Any, F]` -> `Tuple.Fold`.
        """
        match tr.info:
        case (ab: AliasingBounds) if ab.isMatchAlias: tr
        case (ab: AliasingBounds):
            body =
                match ab.alias:
                case (alias: HKTypeLambda): alias.resType
                case alias: alias

            match body:
            case AppliedType(tycon: TypeRef, _): underlyingMatchAlias(tycon)
            case _: NoType
        case _: NoType

    def isNonRecursiveMatchAlias(tr: TypeRef)(using Context): Boolean =
        """ True if `tr` expands to a match alias whose body does not refer back to it,
            so keeping `tr`'s application in `AppliedType` form is sound and terminating.
            Preserves the alias tycon for structural subtyping, including
            indirections like `type DecodeAlias = Decode`. Recursive match aliases
            (`Tuple.Fold`, `type IAnyType = Tuple.Fold[...]`) are excluded so their
            reduced applied form hash-conses and subtyping terminates.
        """
        match underlyingMatchAlias(tr):
        case (underlying: TypeRef):
            match underlying.info:
            case (ab: AliasingBounds): not ab.alias.existsPart(_.typeSymbol `eq` underlying.symbol)
            case _: False
        case _: False

    def noBounds(tp: Type): Type =
        """ Assert type is not a TypeBounds instance and return it unchanged"""
        match tp:
        case (tp: TypeBounds): raise new AssertionError("no TypeBounds allowed")
        case _: tp

    object EtaExpansion:
        """ Extractor for

              [X1: B1, ..., Xn: Bn] -> C[X1, ..., Xn]

            where B1, ..., Bn are bounds of the type parameters of the class C.

            @param tycon     C
        """
        private def weakerBounds(tp: HKTypeLambda, fn: Type)(using Context): Boolean =
            """ Test that the parameter bounds in a hk type lambda `[X1,...,Xn] => C[X1, ..., Xn]`
                contain the bounds of the type parameters of `C`. This is necessary to be able to
                contract the hk lambda to `C`.
            """
            onlyEmptyBounds = tp.typeParams.forall(_.paramInfo == TypeBounds.empty)
            # Note: this pre-test helps efficiency. It is also necessary to workaround  #9965 since in some cases
            # tparams is empty. This can happen when we change the owners of inlined local
            # classes in mapSymbols. See pos/reference/delegates.scala for an example.
            # In this case, we can still return true if we know that the hk lambda bounds
            # are empty anyway.
            onlyEmptyBounds or:
                tparams = fn.typeParams
                paramRefs = tparams.map(_.paramRef)
                prefix = fn.normalizedPrefix
                owner = fn.typeSymbol.maybeOwner
                # see tests/neg/variances-constr.scala
                # its B parameter should have info <: Any, using class C as the owner
                # rather than info <: A, using class Inner2 as the owner
                tp.typeParams.corresponds(tparams): (param1, param2) =>
                    param2.paramInfo.asSeenFrom(prefix, owner) `frozen_<:<` param1.paramInfo.substParams(tp, paramRefs)

        def unapply(tp: Type)(using Context): Option[Type] =
            match tp:
            case HKTypeLambda(tparams, AppliedType(fn, args)) as tp if fn.typeSymbol.isClass and tparams.hasSameLengthAs(args) and args.lazyZip(tparams).forall((arg, tparam) => arg == tparam.paramRef) and weakerBounds(tp, fn):
                Some(fn)
            case _: `None`
    end EtaExpansion

    def EtaExpandIfHK(tparams: List[TypeParamInfo], args: List[Type])(using Context): List[Type] =
        """ Adapt all arguments to possible higher-kinded type parameters using etaExpandIfHK"""
        if (tparams.isEmpty): args
        else: args.zipWithConserve(tparams)((arg, tparam) => arg.etaExpandIfHK(tparam.paramInfoOrCompleter))

    open class Reducer(tycon: TypeLambda, args: List[Type])(using Context) extends TypeMap:
        """ A type map that tries to reduce (part of) the result type of the type lambda `tycon`
            with the given `args`(some of which are wildcard arguments represented by type bounds).
            Non-wildcard arguments are substituted everywhere as usual. A wildcard argument
            `>: L <: H` is substituted for a type lambda parameter `X` only under certain conditions.

            1. If Mode.AllowLambdaWildcardApply is set:
            The wildcard argument is substituted only if `X` appears in a toplevel application of the form

                  C[..., X, ...]

            and there are no other occurrences of `X` in the reduced type. In that case
            the refinement above is replaced by

                  C[..., ? >: L <: H, ...]

            The `allReplaced` field indicates whether all occurrences of type lambda parameters
            in the reduced type have been replaced with arguments.

            2. If Mode.AllowLambdaWildcardApply is not set:
            All `X` arguments are replaced by:

                  ? >: L <: H

            Any other occurrence of `X` in `tycon` is replaced by `U`, if the
            occurrence of `X` in `tycon` is covariant, or nonvariant, or by `L`,
            if the occurrence is contravariant.

            The idea is that the `AllowLambdaWildcardApply` mode is used to check whether
            a type can be soundly reduced, and to give an error or warning if that
            is not the case. By contrast, the default mode, with `AllowLambdaWildcardApply`
            not set, reduces all applications even if this yields a different type, so
            its postcondition is that no type parameters of `tycon` appear in the
            result type. Using this mode, we can guarantee that `appliedTo` will never
            produce a higher-kinded application with a type lambda as type constructor.
        """
        private var available := (0 `until` args.length).toSet
        var allReplaced: Boolean := True
        open def hasWildcardArg(p: TypeParamRef): Boolean = p.binder == tycon and isBounds(args(p.paramNum))

        open def canReduceWildcard(p: TypeParamRef): Boolean =
            not ctx.mode.`is`(Mode.AllowLambdaWildcardApply) or available.contains(p.paramNum)

        open def atNestedLevel(op: => Type): Type =
            saved = available
            available := Set()
            try: op
            finally: available := saved

        # If this is a reference to a reducable type parameter corresponding to a
        # wildcard argument, return the wildcard argument, otherwise apply recursively.
        open def applyArg(arg: Type): Type =
            match arg:
            case (p: TypeParamRef) if hasWildcardArg(p) and canReduceWildcard(p):
                available -= p.paramNum
                args(p.paramNum)
            case _: atNestedLevel(apply(arg))

        open def apply(t: Type): Type =
            match t:
            case AppliedType(tycon, args1) as t if tycon.typeSymbol.isClass:
                t.derivedAppliedType(apply(tycon), args1.mapConserve(applyArg))
            case RefinedType(parent, name, TypeAlias(info)) as t:
                t.derivedRefinedType(apply(parent), name, applyArg(info).bounds)
            case (p: TypeParamRef) if p.binder == tycon:
                match args(p.paramNum):
                case TypeBounds(lo, hi):
                    if (ctx.mode.`is`(Mode.AllowLambdaWildcardApply)):
                        allReplaced := False
                        p
                    else if (variance < 0): lo
                    else: hi
                case arg: arg
            case (_: TypeBounds) | (_: AppliedType): atNestedLevel(mapOver(t))
            case _: mapOver(t)

from .TypeApplications import *

trait TypeApplications:
    """ Methods for modeling type application. Its extension methods are available
        on all types, since object `Types` extends this trait.
    """
    extension (_self_ : Type):
        def typeParams(using Context): List[TypeParamInfo] =
            """ The type parameters of this type are:
                For a ClassInfo type, the type parameters of its class.
                For a typeref referring to a class, the type parameters of the class.
                For a refinement type, the type parameters of its parent, dropping
                any type parameter that is-rebound by the refinement.
            """
            record("typeParams")

            def isTrivial(prefix: Type, tycon: Symbol) =
                match prefix:
                case (prefix: ThisType): prefix.cls `eq` tycon.owner
                case (prefix: TermRef):
                    sym = prefix.symbol
                    sym.`is`(Module) and sym.isStatic and (sym.moduleClass `eq` tycon.owner)
                case NoPrefix: True
                case _: False

            # This `handleRecursive` is load-bearing!
            # It is possible to end up in infinite recursion here,
            # and if we don't surround the match with a `handleRecursive`, this function is tail-recursive,
            # so the compiler loops forever. See, e.g., neg/i9328.scala.
            ctx.handleRecursive("type parameters of", _self_):
                match _self_ :
                case (_self_ : TypeRef):
                    tsym = _self_.symbol
                    if (tsym.isClass): tsym.typeParams
                    else:
                        match tsym.infoOrCompleter:
                        case (info: LazyType) if isTrivial(_self_.prefix, tsym):
                            tparams = info.completerTypeParams(tsym)
                            # Completers sometimes represent parameters as symbols where
                            # the completed type represents them as paramrefs. Make sure we get
                            # a stable result by calling `typeParams` recursively. Test case
                            # is pos/i19942.scala, where parameter F0 has initially a Namer#TypeDefCompleter.
                            # After calling its completerTypeParams, we get a list of parameter symbols
                            # and as a side effect F0 is completed. Calling typeParams on the completed
                            # type gives a list of paramrefs.
                            if tsym.isCompleted: tsym.info.typeParams else: tparams
                        case _: _self_.info.typeParams
                case (_self_ : AppliedType):
                    if (_self_.tycon.typeSymbol.isClass): Nil else: _self_.superType.typeParams
                case (_self_ : ClassInfo): _self_.cls.typeParams
                case (_self_ : HKTypeLambda): _self_.typeParams
                case (_: SingletonType) | (_: RefinedType) | (_: RecType): Nil
                case (_self_ : WildcardType): _self_.optBounds.typeParams
                case (_self_ : TypeProxy): _self_.superType.typeParams
                case _: Nil

        def substTypeParams(tycon: Type, to: List[Type])(using Context): Type =
            """ Substitute in `self` the type parameters of `tycon` by some other types."""
            match (tycon.typeParams: @unchecked):
            case LambdaParam(lam, _) :: _: _self_.substParams(lam, to)
            case (params: List[Symbol @unchecked]): _self_.subst(params, to)

        def hkTypeParams(using Context): List[TypeParamInfo] =
            """ If `self` is a higher-kinded type, its type parameters, otherwise Nil"""
            if (isLambdaSub): typeParams else: Nil

        def typeParamSymbols(using Context): List[TypeSymbol] =
            """ If `self` is a generic class, its type parameter symbols, otherwise Nil"""
            match typeParams:
            case (_: Symbol) :: _ as tparams:
                assert(tparams.forall(_.isInstanceOf[Symbol]))
                tparams.asInstanceOf[List[TypeSymbol]]
            # Note: Two successive calls to typeParams can yield different results here because
            # of different completion status. I.e. the first call might produce some symbols,
            # whereas the second call gives some LambdaParams. This was observed
            # for ticket0137.scala
            case _: Nil

        open def isLambdaSub(using Context): Boolean = hkResult.exists
        """ Is self type bounded by a type lambda or AnyKind?"""

        open def hasSimpleKind(using Context): Boolean =
            """ Is self type of kind "*"?"""
            typeParams.isEmpty and not _self_.hasAnyKind or:
                alias = _self_.dealias
                (alias `ne` _self_) and alias.hasSimpleKind

        open def topType(using Context): Type =
            """ The top type with the same kind as `self`. This is largest type capturing
                the parameter shape of a type without looking at precise bounds.
                  - The top-type of simple-kinded types is Any
                  - A kind like (* -> *) -> * is represented by the top type [X1 <: [X2] =>> Any] =>> Any
            """
            if _self_.hasSimpleKind: defn.AnyType
            else:
                match _self_.etaExpand:
                case (tp: HKTypeLambda): tp.derivedLambdaType(resType = tp.resultType.topType)
                case _: defn.AnyKindType

        open def hkResult(using Context): Type =
            """ If self type is higher-kinded, its result type, otherwise NoType.
                Note: The hkResult of an any-kinded type is again AnyKind.
            """
            match _self_.dealias:
            case (_self_ : TypeRef):  # avoid forcing symbol if it's a class, not an alias to a HK type lambda
                if _self_.symbol == defn.AnyKindClass: _self_
                else if _self_.symbol.isClass: NoType
                else: _self_.info.hkResult
            case (_self_ : AppliedType):
                if (_self_.tycon.typeSymbol.isClass): NoType else: _self_.superType.hkResult
            case (_self_ : HKTypeLambda): _self_.resultType
            case (_: SingletonType) | (_: RefinedType) | (_: RecType): NoType
            case (_self_ : WildcardType): _self_.optBounds.hkResult
            case (_self_ : TypeVar):
                # Using `origin` instead of `underlying`, as is done for typeParams,
                # avoids having to set ephemeral in some cases.
                _self_.origin.hkResult
            case (_self_ : TypeProxy): _self_.superType.hkResult
            case _: NoType

        open def hasSameKindAs(other: Type)(using Context): Boolean =
            """ Do self and other have the same kinds (not counting bounds and variances)?
                Note: An any-kinded type "has the same kind" as any other type.
            """
            def isAnyKind(tp: Type) =
                match tp:
                case (tp: TypeRef): tp.symbol == defn.AnyKindClass
                case _: False

            selfResult = _self_.hkResult
            otherResult = other.hkResult
            isAnyKind(selfResult) or isAnyKind(otherResult) or:
                if (selfResult.exists):
                    otherResult.exists and selfResult.hasSameKindAs(otherResult)
                    and _self_.typeParams.corresponds(other.typeParams)((sparam, oparam) => sparam.paramInfo.hasSameKindAs(oparam.paramInfo))
                else: not otherResult.exists

        open def safeDealias(using Context): Type =
            """ Dealias type if it can be done without forcing the TypeRef's info"""
            match _self_ :
            case (_self_ : TypeRef) if _self_.denot.exists and _self_.symbol.isAliasType and not _self_.symbol.isProvisional:
                _self_.superType.stripTypeVar.safeDealias
            case _: _self_

        open def etaExpand(using Context): Type =
            """ Convert a type constructor `TC` which has type parameters `X1, ..., Xn`
                to `[X1, ..., Xn] -> TC[X1, ..., Xn]`.
            """
            tparams = _self_.typeParams
            resType = _self_.appliedTo(tparams.map(_.paramRef))
            match _self_.dealias:
            case (_self_ : TypeRef) if tparams.nonEmpty and _self_.symbol.isClass:
                owner = _self_.symbol.owner
                # Calling asSeenFrom on the type parameter infos is important
                # so that class type references within another prefix have
                # their type parameters' info fixed.
                # e.g. from pos/i18569:
                #    trait M1:
                #      trait A
                #      trait F[T <: A]
                #    object M2 extends M1
                # Type parameter T in M1.F has an upper bound of M1#A
                # But eta-expanding M2.F should have type parameters with an upper-bound of M2.A.
                # So we take the prefix M2.type and the F symbol's owner, M1,
                # to call asSeenFrom on T's info.
                HKTypeLambda(tparams.map(_.paramName))(tl =>
                    tparams.map: p =>
                        HKTypeLambda.toPInfo(tl.integrate(tparams, p.paramInfo.asSeenFrom(_self_.prefix, owner)))
                , tl => tl.integrate(tparams, resType))
            case _: HKTypeLambda.fromParams(tparams, resType)

        open def ensureLambdaSub(using Context): Type =
            """ If self is not lambda-bound, eta expand it."""
            if isLambdaSub: _self_
            else:
                assert(_self_.typeParams.nonEmpty, _self_)
                _self_.etaExpand

        open def etaExpandIfHK(bound: Type)(using Context): Type =
            """ Eta expand if `self` is a (non-lambda) class reference and `bound` is a higher-kinded type"""
            hkParams = bound.hkTypeParams
            if (hkParams.isEmpty): _self_
            else:
                match _self_ :
                case (_self_ : TypeRef) if _self_.symbol.isClass and _self_.typeParams.hasSameLengthAs(hkParams):
                    etaExpand
                case _: _self_

        open def etaCollapse(using Context): Type =
            """ Maps [Ts] => C[Ts] to C"""
            match _self_ :
            case EtaExpansion(classType): classType
            case _: _self_

        def appliedTo(args: List[Type])(using Context): Type =
            """ The type representing

                   T[U1, ..., Un]

                where
                @param  self   = `T`
                @param  args   = `U1,...,Un`
            """
            record("appliedTo")
            typParams = _self_.typeParams
            stripped = _self_.stripTypeVar
            dealiased = stripped.safeDealias
            if (args.isEmpty or ctx.erasedTypes): _self_
            else:
                match dealiased:
                case (dealiased: HKTypeLambda):
                    def tryReduce =
                        if (not args.exists(isBounds)):
                            followAlias =
                                Config.simplifyApplications and:
                                    match dealiased.resType:
                                    case AppliedType(tyconBody, dealiasedArgs):
                                        # Reduction should not affect type inference when it's
                                        # just eta-reduction (ignoring variance annotations).
                                        # See i2201*.scala for examples where more aggressive
                                        # reduction would break type inference.
                                        dealiased.paramRefs == dealiasedArgs or defn.isCompiletimeAppliedType(tyconBody.typeSymbol)
                                    case _: False

                            if (dealiased `eq` stripped) or followAlias:
                                paramsWithoutArg = dealiased.typeParams.drop(args.length).map(_.paramRef)

                                hasParamsWithoutArg =
                                    paramsWithoutArg.nonEmpty
                                    and dealiased.resType.existsPart(paramsWithoutArg.contains, forceLazy = False)

                                if hasParamsWithoutArg: AppliedType(_self_, args)
                                else:
                                    ctx.handleRecursive("try to instantiate", () => i"{dealiased}[{args}%, %]"):
                                        instantiated = dealiased.instantiate(args)
                                        if (followAlias): instantiated.normalized else: instantiated
                            else: AppliedType(_self_, args)
                        else:
                            match stripped:
                            case (tr: TypeRef) if tr.info.isMatchAlias: AppliedType(stripped, args)
                            case (tr: TypeRef) if isNonRecursiveMatchAlias(tr): dealiased.instantiate(args).normalized
                            case _:
                                match dealiased.resType:
                                case AppliedType(tycon, args1) if tycon.safeDealias `ne` tycon:
                                    dealiased.derivedLambdaType(resType = tycon.safeDealias.appliedTo(args1)).appliedTo(args)
                                case _:
                                    reducer = new Reducer(dealiased, args)
                                    reduced = reducer(dealiased.resType)
                                    if reducer.allReplaced: reduced else: AppliedType(dealiased, args)

                    tryReduce
                case (dealiased: PolyType): dealiased.instantiate(args)
                case (dealiased: AndType):
                    dealiased.derivedAndType(dealiased.tp1.appliedTo(args), dealiased.tp2.appliedTo(args))
                case (dealiased: OrType):
                    dealiased.derivedOrType(dealiased.tp1.appliedTo(args), dealiased.tp2.appliedTo(args))
                case (dealiased: AliasingBounds): dealiased.derivedAlias(dealiased.alias.appliedTo(args))
                case (dealiased: TypeBounds):
                    dealiased.derivedTypeBounds(dealiased.lo.appliedTo(args), dealiased.hi.appliedTo(args))
                case (dealiased: LazyRef): LazyRef.of(dealiased.ref.appliedTo(args))
                case (dealiased: WildcardType):
                    WildcardType(dealiased.optBounds.orElse(TypeBounds.empty).appliedTo(args).bounds)
                case (dealiased: TypeRef) if dealiased.symbol == defn.NothingClass: dealiased
                case dealiased: AppliedType(_self_, args)

        def appliedTo(arg: Type)(using Context): Type = appliedTo(arg :: Nil)
        def appliedTo(arg1: Type, arg2: Type)(using Context): Type = appliedTo(arg1 :: arg2 :: Nil)

        def applyIfParameterized(args: List[Type])(using Context): Type =
            if (typeParams.nonEmpty): appliedTo(args) else: _self_

        def safeAppliedTo(args: List[Type])(using Context): Type =
            """ A cycle-safe version of `appliedTo` where computing type parameters do not force
                the type constructor. Instead, if the type constructor is completing, we make
                up hk type parameters matching the arguments. This is needed when unpickling
                Scala2 files such as `scala.collection.generic.Mapfactory`.
            """
            match _self_ :
            case (_self_ : TypeRef) if not _self_.symbol.isClass and _self_.symbol.isCompleting:
                AppliedType(_self_, args)
            case _: appliedTo(args)

        def toBounds(using Context): TypeBounds =
            """ Turns non-bounds types to type bounds.
                A (possible lambda abstracted) match type is turned into a match alias.
                Every other type is turned into a type alias
            """
            match _self_ :
            case (_self_ : TypeBounds): _self_  # this can happen for wildcard args
            case _: AliasingBounds(_self_)

        open def translateParameterized(`from`: ClassSymbol, to: ClassSymbol, wildcardArg: Boolean = False)(using Context): Type =
            """ Translate a type of the form From[T] to either To[T] or To[? <: T] (if `wildcardArg` is set). Keep other types as they are.
                `from` and `to` must be static classes, both with one type parameter, and the same variance.
                Do the same for by name types => From[T] and => To[T]
            """
            match _self_ :
            case ExprType(tp) as _self_ : _self_.derivedExprType(tp.translateParameterized(`from`, to))
            case _:
                if (_self_.derivesFrom(`from`)):
                    # NOTE: we assume the `To` class is covariant s.t.
                    # `To[T] X To[U] <:< To[T | U]` where X ::= `&` | `|`
                    def elemType(tp: Type): Type =
                        match tp.widenDealias:
                        case (tp: OrType):
                            if tp.tp1.isBottomType: elemType(tp.tp2)
                            else if tp.tp2.isBottomType: elemType(tp.tp1)
                            else: tp.derivedOrType(elemType(tp.tp1), elemType(tp.tp2))
                        case AndType(tp1, tp2) as tp:
                            if sourceVersion.enablesDistributeAnd: tp.derivedAndType(elemType(tp1), elemType(tp2))
                            else: OrType(elemType(tp1), elemType(tp2), soft = False)
                        case _: tp.baseType(`from`).argInfos.headOption.getOrElse(defn.NothingType)
                    end elemType

                    arg = elemType(_self_)
                    arg1 = if (wildcardArg): TypeBounds.upper(arg) else: arg
                    to.typeRef.appliedTo(arg1)
                else: _self_

        open def translateFromRepeated(toArray: Boolean, translateWildcard: Boolean = False)(using Context): Type =
            """ If this is a repeated parameter `*T`, translate it to either `Seq[T]` or
                `Array[? <: T]` depending on the value of `toArray`.
                Additionally, if `translateWildcard` is true, a wildcard type
                will be translated to `*<?>`.
                Other types are kept as-is.
            """
            seqClass = if (toArray): defn.ArrayClass else: defn.SeqClass
            if translateWildcard and _self_.isInstanceOf[WildcardType]: seqClass.typeRef.appliedTo(WildcardType)
            else if _self_.isRepeatedParam:
                # We want `Array[? <: T]` because arrays aren't covariant until after
                # erasure. See `tests/pos/i5140`.
                translateParameterized(defn.RepeatedParamClass, seqClass, wildcardArg = toArray)
            else: _self_

        open def translateToRepeated(`from`: ClassSymbol)(using Context): Type =
            """ Translate a `From[T]` into a `*T`."""
            translateParameterized(`from`, defn.RepeatedParamClass)

        open def translateJavaArrayElementType(using Context): Type =
            """ Translate `T` to `T & Object` in the situations where an `Array[T]`
                coming from Java would need to be interpreted as an `Array[T & Object]`
                to be erased correctly.

                `Object` is the top-level type in Java, but when it appears in a Java
                signature we replace it by a special `FromJavaObject` type for
                convenience, this in turns requires us to special-case generic arrays as
                described in case 3 in the documentation of `FromJavaObjectSymbol`. This
                is necessary because a fully generic Java array erases to an array of
                Object, whereas a fully generic Scala array erases to Object to allow
                primitive arrays as subtypes.

                Note: According to
                <http://cr.openjdk.java.net/~briangoetz/valhalla/sov/02-object-model.html>,
                it's possible that future JVMs will consider that:

                    int[] <: Integer[] <: Object[]

                So hopefully our grand-children will not have to deal with this non-sense!
            """
            # A type parameter upper-bounded solely by `FromJavaObject` has `ObjectClass` as its classSymbol
            if _self_.typeSymbol.isAbstractOrParamType and (_self_.classSymbol `eq` defn.ObjectClass):
                # The order is important here since Java intersections erase to their first operand
                AndType(defn.ObjectType, _self_)
            else: _self_

        def argInfos(using Context): List[Type] =
            """ If this is an encoding of a (partially) applied type, return its arguments,
                otherwise return Nil.
                Existential types in arguments are returned as TypeBounds instances.
            """
            match _self_.stripped:
            case FlexibleType(hi): hi.argInfos
            case AppliedType(tycon, args): args
            case _: Nil

        def functionArgInfos(using Context): List[Type] =
            """ If this is an encoding of a function type, return its arguments, otherwise return Nil.
                Handles poly functions gracefully.
            """
            match _self_.dealias:
            case defn.PolyFunctionOf(mt: MethodType): (mt.paramInfos :+ mt.resultType)
            case _: _self_.dropFunctionRefinement.dealias.argInfos

        open def argTypes(using Context): List[Type] = argInfos `mapConserve` noBounds
        """ Argument types where existential types in arguments are disallowed"""

        open def argTypesLo(using Context): List[Type] = argInfos.mapConserve(_.loBound)
        """ Argument types where existential types in arguments are approximated by their lower bound"""

        open def argTypesHi(using Context): List[Type] = argInfos.mapConserve(_.hiBound)
        """ Argument types where existential types in arguments are approximated by their upper bound"""

        def argInfo(using Context): Type =
            """ If this is the image of a type argument; recover the type argument,
                otherwise NoType.
            """
            match _self_ :
            case (_self_ : TypeAlias): _self_.alias
            case (_self_ : TypeBounds): _self_
            case _: NoType

        open def dropAlias(using Context): Type =
            """ If this is a type alias, its underlying type, otherwise the type itself"""
            match _self_ :
            case TypeAlias(alias): alias
            case _: _self_

        open def elemType(using Context): Type =
            """ The element type of a sequence or array"""
            match _self_.widenDealias:
            case defn.ArrayOf(elemtp): elemtp
            case JavaArrayType(elemtp): elemtp
            case (tp: OrType) if tp.tp1.isBottomType: tp.tp2.elemType
            case (tp: OrType) if tp.tp2.isBottomType: tp.tp1.elemType
            case _:
                _self_.baseType(defn.SeqClass).orElse(_self_.baseType(defn.ArrayClass)).argInfos.headOption.getOrElse:
                    NoType
