# package dotty.tools
# package dotc
# package typer
from .core import *
from .core.TypeErrors import TypeError
from .ast import *
from .Contexts import *
from .Types import *
from .Denotations import *
from .Names import *
from .StdNames import *
from .NameOps import *
from .Symbols import *
from .NameKinds import DepParamName
from .Trees import *
from .Constants import *
from .util import Stats, SimpleIdentityMap, SimpleIdentitySet
from .Decorators import *
from .Uniques import *
from .Flags import Method, Transparent
from .inlines import Inlines
from .config import Feature, SourceVersion
from .config.Printers import typr
from .Inferencing import *
from .ErrorReporting import *
from .util import SourceFile
from .util.Spans import NoSpan, Span
from .TypeComparer import necessarySubType
from .reporting import *
from .reporting.messages import TypeMismatchMsg
from scala.annotation.internal import sharable

object ProtoTypes:
    from .tpd import *

    trait Compatibility:
        """ A trait defining an `isCompatible` method."""
        def viewExists(tp: Type, pt: Type)(using Context): Boolean
        """ Is there an implicit conversion from `tp` to `pt`?"""

        open def isCompatible(tp: Type, pt: Type)(using Context): Boolean =
            """ A type `tp` is compatible with a type `pt` if one of the following holds:
                  1. `tp` is a subtype of `pt`
                  2. `pt` is by name parameter type, and `tp` is compatible with its underlying type
                  3. there is an implicit conversion from `tp` to `pt`.
                  4. `tp` is a numeric subtype of `pt` (this case applies even if implicit conversions are disabled)
                If `pt` is a by-name type, we compare against the underlying type instead.
            """
            (tp.widenExpr `relaxed_<:<` pt.widenExpr) or viewExists(tp, pt)

        open def necessarilyCompatible(tp: Type, pt: Type)(using Context): Boolean =
            """ Like normalize and then isCompatible, but using a subtype comparison with
                necessary eithers that does not unnecessarily truncate the constraint space,
                returning false instead.
            """
            tpn = normalize(tp, pt, followIFT = not defn.isContextFunctionType(pt))
            necessarySubType(tpn, pt) or tpn.isValueSubType(pt) or viewExists(tpn, pt)

        open def normalizedCompatible(tp: Type, pt: Type, keepConstraint: Boolean)(using Context): Boolean =
            """ Test compatibility after normalization.
                If `keepConstraint` is false, the current constraint set will not be modified by this call.
            """
            def testCompat(using Context): Boolean =
                normTp = normalize(tp, pt)
                isCompatible(normTp, pt) or pt.isRef(defn.UnitClass) and normTp.isParameterless

            if keepConstraint:
                match tp.widenSingleton:
                case (poly: PolyType):
                    newctx = ctx.fresh.setNewTyperState()
                    result = testCompat(using newctx)
                    typr.println:
                        i"normalizedCompatible for {poly}, {pt} = {result}\n                   |constraint was: {ctx.typerState.constraint}\n                   |constraint now: {newctx.typerState.constraint}"
                    if result and (ctx.typerState.constraint `ne` newctx.typerState.constraint):
                        newctx.typerState.commit()
                    result
                case _: testCompat
            else: explore(testCompat)
        end normalizedCompatible

        private def disregardProto(pt: Type)(using Context): Boolean = pt.dealias.isRef(defn.UnitClass)

        open def constrainResult(mt: Type, pt: Type)(using Context): Boolean =
            """ Check that the result type of the current method
                fits the given expected result type.
            """
            trace(i"constrainResult({mt}, {pt})", typr):
                savedConstraint = ctx.typerState.constraint

                res =
                    match pt.widenExpr:
                    case (pt: FunProto):
                        match mt:
                        case (mt: MethodType):
                            constrainResult(resultTypeApprox(mt), pt.resultType) and:
                                if pt.constrainResultDeep and mt.isImplicitMethod == (pt.applyKind == ApplyKind.Using):
                                    pt.args.lazyZip(mt.paramInfos).forall: (arg, paramInfo) =>
                                        pt.typedArg(arg, paramInfo).tpe <:< paramInfo
                                else: True
                        case _: True
                    case (_: ValueTypeOrProto) if not disregardProto(pt): necessarilyCompatible(mt, pt)
                    case (pt: WildcardType) if pt.optBounds.exists: necessarilyCompatible(mt, pt)
                    case _: True

                if not res: ctx.typerState.constraint := savedConstraint
                res

        open def constrainResult(meth: Symbol, mt: Type, pt: Type)(using Context): Boolean =
            """ Constrain result with two special cases:
                 1. If `meth` is a transparent inlineable method in an inlineable context,
                    we should always succeed and not constrain type parameters in the expected type,
                    because the actual return type can be a subtype of the currently known return type.
                    However, we should constrain parameters of the declared return type. This distinction is
                    achieved by replacing expected type parameters with wildcards.
                 2. When constraining the result of a primitive value operation against
                    a precise typevar, don't lower-bound the typevar with a non-singleton type.
            """
            def constFoldException(pt: Type): Boolean =
                match pt.dealias:
                case (tvar: TypeVar):
                    tvar.isPrecise and meth.`is`(Method) and meth.owner.isPrimitiveValueClass and mt.resultType.isPrimitiveValueType
                    and not mt.resultType.isSingleton
                case (tparam: TypeParamRef): constFoldException(ctx.typerState.constraint.typeVarOfParam(tparam))
                case _: False

            constFoldException(pt) or:
                if Inlines.isInlineable(meth):
                    # Stricter behaviour in 3.4+: do not apply `wildApprox` to non-transparent inlines
                    # unless their return type is a MatchType. In this case there's no reason
                    # not to constrain type variables in the expected type. For transparent inlines
                    # we do not want to constrain type variables in the expected type since the
                    # actual return type might be smaller after instantiation. For inlines returning
                    # MatchTypes we do not want to constrain because the MatchType might be more
                    # specific after instantiation. TODO: Should we also use Wildcards for non-inline
                    # methods returning MatchTypes?
                    if Feature.sourceVersion.isAtLeast(SourceVersion.`3.4`):
                        if meth.`is`(Transparent) or mt.resultType.isMatchAlias:
                            constrainResult(mt, wildApprox(pt))
                            # do not constrain the result type of transparent inline methods
                            True
                        else: constrainResult(mt, pt)
                    else:
                        # Best-effort to fix https://github.com/scala/scala3/issues/9685 in the 3.3.x series
                        # while preserving source compatibility as much as possible
                        constrainResult(mt, wildApprox(pt)) or meth.`is`(Transparent)
                else: constrainResult(mt, pt)
        end constrainResult
    end Compatibility

    object NoViewsAllowed extends Compatibility:
        override def viewExists(tp: Type, pt: Type)(using Context): Boolean = False

    trait FixedProto extends ProtoType:
        """ A trait for prototypes that map to themselves"""
        open def map(tm: TypeMap)(using Context): ProtoType = self
        open def fold[T](x: T, ta: TypeAccumulator[T])(using Context): T = x
        override open def toString: String = getClass.toString

    trait MatchAlways extends FixedProto:
        """ A trait for prototypes that match all types"""
        open def isMatchedBy(tp1: Type, keepConstraint: Boolean)(using Context): Boolean = True

    abstract case class IgnoredProto(ignored: Type) extends CachedGroundType, MatchAlways:
        """ A class marking ignored prototypes that can be revealed by `deepenProto`"""
        private var myWasDeepened := False
        override def revealIgnored = ignored

        override def deepenProto(using Context): Type =
            myWasDeepened := True
            ignored

        override def deepenProtoTrans(using Context): Type = ignored.deepenProtoTrans

        override def isMatchedBy(tp1: Type, keepConstraint: Boolean)(using Context): Boolean =
            def takesParams(tp: Type): Boolean =
                match tp:
                case (tp: PolyType): takesParams(tp.resType)
                case MethodType(pnames): pnames.nonEmpty and not tp.isImplicitMethod
                case _: False

            match ignored:
            case (ignored: SelectionProto) if ignored.name != nme.apply:
                # Non-implicit methods that take at least one parameter don't match ignored
                # selection protos unless the selection is via `apply`. This is because a
                # match of a different selection would require an eta expansion _and_ an
                # implicit conversion, which is not allowed. So the prototype would not
                # match even if implicit conversions were present. Test case: i23773a.scala.
                not takesParams(tp1.widen)
            case _: True

        def wasDeepened: Boolean = myWasDeepened
        """ Did someone look inside via deepenProto? Used for error deagniostics
            to give a more extensive expected type.
        """

        override def computeHash(bs: Hashable.Binders): Int = doHash(bs, ignored)
    end IgnoredProto

    class CachedIgnoredProto(ignored: Type) extends IgnoredProto(ignored)

    object IgnoredProto:
        def apply(ignored: Type)(using Context): IgnoredProto =
            match ignored:
            case (ignored: IgnoredProto): ignored
            case _: unique(CachedIgnoredProto(ignored))

    abstract case class SelectionProto(name: Name, memberProto: Type, compat: Compatibility, privateOK: Boolean, nameSpan: Span) extends CachedProxyType, ProtoType, ValueTypeOrProto:
        """ A prototype for expressions [] that are part of a selection operation:

                 [ ].name: proto
        """
        private def hasUnknownMembers(tp: Type)(using Context): Boolean =
            """ Is the set of members of this type unknown, in the sense that we
                cannot compute a non-trivial upper approximation? This is the case if:
                  1. The type has Nothing or Wildcard as a prefix or underlying type
                  2. The type is an abstract type with a lower bound that has a unknown
                     members and an upper bound that is both provisional and has unknown members.
                  3. The type is an uninstiated type var with a lower that has unknown members.
                  4. Type proxies have unknown members if their super types do
            """
            match tp:
            case (tp: WildcardType): True
            case NoType: True
            case (tp: TypeRef):
                sym = tp.symbol
                sym == defn.NothingClass or not sym.isClass and not sym.isStatic and:
                    hasUnknownMembers(tp.prefix) or local:
                        bound = tp.info.hiBound
                        bound.isProvisional and hasUnknownMembers(bound)
                    and hasUnknownMembers(tp.info.loBound)
            case (tp: TypeVar) if not tp.isInstantiated: hasUnknownMembers(TypeComparer.bounds(tp.origin).lo)
            case (tp: AppliedType): hasUnknownMembers(tp.tycon) or hasUnknownMembers(tp.superType)
            case (tp: TypeProxy): hasUnknownMembers(tp.superType)
            # It woukd make sense to also include And/OrTypes, but that leads to
            # infinite recursions, as observed for instance for t2399.scala.
            case _: False

        override def isMatchedBy(tp1: Type, keepConstraint: Boolean)(using Context): Boolean =
            name == nme.WILDCARD or hasUnknownMembers(tp1) or:
                try:
                    mbr = if privateOK: tp1.member(name) else: tp1.nonPrivateMember(name)

                    def qualifies(m: SingleDenotation) =
                        isAccessible = not m.symbol.exists or m.symbol.isAccessibleFrom(tp1, superAccess = True)
                        isAccessible
                        and (memberProto.isRef(defn.UnitClass) or tp1.isValueType and compat.normalizedCompatible(NamedType(tp1, name, m), memberProto, keepConstraint))

                    # Note: can't use `m.info` here because if `m` is a method, `m.info`
                    #       loses knowledge about `m`'s default arguments.
                    mbr.hasAltWithInline(qualifies)
                except TypeError as ex:
                    # A scenario where this can happen is in pos/15673.scala:
                    # We have a type `CC[A]#C` where `CC`'s upper bound is `[X] => Any`, but
                    # the current constraint stipulates CC <: SeqOps[...], where `SeqOps` defines
                    # the `C` parameter. We try to resolve this using `argDenot` but `argDenot`
                    # consults the base type of `CC`, which is not `SeqOps`, so it does not
                    # find a corresponding argument. In fact, `argDenot` is not allowed to
                    # consult short-lived things like the current constraint, so it has no other
                    # choice. The problem will be healed later, when normal selection fails
                    # and we try to instantiate type variables to compensate. But we have to make
                    # sure we do not issue a type error before we get there.
                    False

        def underlying(using Context): Type = WildcardType

        def derivedSelectionProto(name: Name, memberProto: Type, compat: Compatibility, nameSpan: Span)(using Context): SelectionProto =
            if ((name `eq` self.name) and (memberProto `eq` self.memberProto) and (compat `eq` self.compat) and (nameSpan == self.nameSpan)):
                self
            else: SelectionProto(name, memberProto, compat, privateOK, nameSpan)

        override def isErroneous(using Context): Boolean = memberProto.isErroneous
        override def unusableForInference(using Context): Boolean = memberProto.unusableForInference

        def map(tm: TypeMap)(using Context): SelectionProto =
            derivedSelectionProto(name, tm(memberProto), compat, nameSpan)

        def fold[T](x: T, ta: TypeAccumulator[T])(using Context): T = ta(x, memberProto)

        override def deepenProto(using Context): SelectionProto =
            derivedSelectionProto(name, memberProto.deepenProto, compat, nameSpan)

        override def deepenProtoTrans(using Context): SelectionProto =
            derivedSelectionProto(name, memberProto.deepenProtoTrans, compat, nameSpan)

        override def ignoreSelectionProto(using Context): IgnoredProto = IgnoredProto(self)

        override def computeHash(bs: Hashable.Binders): Int =
            delta = (if (compat `eq` NoViewsAllowed): 1 else: 0) | (if (privateOK): 2 else: 0)
            addDelta(doHash(bs, name, memberProto), delta)

        override def equals(that: Any): Boolean =
            match that:
            case (that: SelectionProto):
                (name `eq` that.name) and memberProto.equals(that.memberProto) and (compat `eq` that.compat)
                and (privateOK == that.privateOK)
            case _: False

    open class CachedSelectionProto(name: Name, memberProto: Type, compat: Compatibility, privateOK: Boolean, nameSpan: Span) extends SelectionProto(name, memberProto, compat, privateOK, nameSpan)

    object SelectionProto:
        def apply(name: Name, memberProto: Type, compat: Compatibility, privateOK: Boolean, nameSpan: Span)(using Context): SelectionProto =
            selproto = new CachedSelectionProto(name, memberProto, compat, privateOK, nameSpan)
            if (compat `eq` NoViewsAllowed): unique(selproto) else: selproto

    def shallowSelectionProto(name: Name, tp: Type, typer: Typer, nameSpan: Span)(using Context): TermType =
        """ Create a selection proto-type, but only one level deep;
            treat constructors specially
        """
        if (name.isConstructorName): WildcardType
        else:
            match tp:
            case (tp: UnapplyFunProto): new UnapplySelectionProto(name, nameSpan)
            case tp: SelectionProto(name, IgnoredProto(tp), typer, privateOK = True, nameSpan)

    open class WildcardSelectionProto extends SelectionProto(nme.WILDCARD, WildcardType, NoViewsAllowed, True, NoSpan)

    @sharable object AnySelectionProto extends WildcardSelectionProto
    """ A prototype for expressions [] that are in some unspecified selection operation

          [].?: ?

        Used to indicate that expression is in a context where the only valid
        operation is further selection. In this case, the expression need not be a value.
        @see checkValue
    """

    @sharable object SingletonTypeProto extends WildcardSelectionProto

    open class UnapplySelectionProto(name: Name, nameSpan: Span) extends SelectionProto(name, WildcardType, NoViewsAllowed, True, nameSpan)
    """ A prototype for selections in pattern constructors"""

    trait ApplyingProto extends ProtoType  # common trait of ViewProto and FunProto

    trait FunOrPolyProto extends ProtoType:  # common trait of PolyProto and FunProto
        open def applyKind: ApplyKind = ApplyKind.Regular

    open class FunProtoState:
        var typedArgs: List[Tree] := Nil
        """ The list of typed arguments, if all arguments are typed"""

        var typedArg: SimpleIdentityMap[untpd.Tree, Tree] := SimpleIdentityMap.empty
        """ A map in which typed arguments can be stored to be later integrated in `typedArgs`."""

        var errorArgs: SimpleIdentitySet[untpd.Tree] := SimpleIdentitySet.empty
        """ The argument that produced errors during typing"""

        var tupledDual: Type := NoType
        """ The tupled or untupled version of this prototype, if it has been computed"""

        var toDrop: Boolean := False
        """ If true, the application of this prototype was canceled."""

    case class FunProto(args: List[untpd.Tree], resType: Type)(typer: Typer, override val applyKind: ApplyKind, state: FunProtoState = new FunProtoState, val constrainResultDeep: Boolean = False)(using protoCtx: Context) extends UncachedGroundType, ApplyingProto, FunOrPolyProto:
        """ A prototype for expressions that appear in function position

            `[](args): resultType`

            @param  args      The untyped arguments to which the function is applied
            @param  resType   The expeected result type
            @param  typer     The typer to use for typing the arguments
            @param  applyKind The kind of application (regular/using/tupled infix operand)
            @param  state     The state object to use for tracking the changes to this prototype
            @param  constrainResultDeep
                              A flag to indicate that constrainResult on this prototype
                              should typecheck and compare the arguments.
        """
        override def resultType(using Context): Type = resType

        def isMatchedBy(tp: Type, keepConstraint: Boolean)(using Context): Boolean =
            args = typedArgs()
            def isPoly(tree: Tree) = tree.tpe.widenSingleton.isInstanceOf[PolyType]
            # See remark in normalizedCompatible for why we can't keep the constraint
            # if one of the arguments has a PolyType.
            typer.isApplicableType(tp, args, resultType, keepConstraint and not args.exists(isPoly))

        def derivedFunProto(args: List[untpd.Tree] = self.args, resultType: Type = self.resultType, typer: Typer = self.typer, constrainResultDeep: Boolean = self.constrainResultDeep): FunProto =
            if (args `eq` self.args) and (resultType `eq` self.resultType) and (typer `eq` self.typer) and constrainResultDeep == self.constrainResultDeep:
                self
            else: new FunProto(args, resultType)(typer, applyKind, constrainResultDeep = constrainResultDeep)

        def allArgTypesAreCurrent()(using Context): Boolean =
            """ @return True if all arguments have types."""
            state.typedArg.size == args.length

        private def isUndefined(tp: Type): Boolean =
            match tp.dealias:
            case (_: WildcardType): True
            case defn.FunctionNOf(args, result, _): args.exists(isUndefined) or isUndefined(result)
            case _: False

        def hasErrorArg = not state.errorArgs.isEmpty
        """ Did an argument produce an error when typing? This means: an error was reported
            and a tree got an error type. Errors of adaptation whree a tree has a good type
            but that type does not conform to the expected type are not counted.
        """

        def hasInnerErrors(t: Tree, argType: Type)(using Context): Boolean =
            """ Does tree have embedded error trees that are not at the outside.
                A nested tree t1 is "at the outside" relative to a tree t2 if
                  - t1 and t2 have the same span, or
                  - t2 is a ascription (t22: T) and t1 is at the outside of t22
                  - t2 is a closure (...) => t22 and t1 is at the outside of t22
            """
            match t:
            case Typed(expr, tpe): hasInnerErrors(expr, argType)
            case closureDef(mdef): hasInnerErrors(mdef.rhs, argType)
            case _:
                t.existsSubTree: t1 =>
                    if t1.typeOpt.isError and t.span.toSynthetic != t1.span.toSynthetic and t.typeOpt != t1.typeOpt:
                        typr.println(i"error subtree {t1} of {t} with {t1.typeOpt}, spans = {t1.span}, {t.span}")
                        match t1.typeOpt:
                        case (errorType: ErrorType) if errorType.msg.isInstanceOf[TypeMismatchMsg]:
                            # if error is caused by an argument type mismatch,
                            # then return false to try to find an extension.
                            # see i20335.scala for test case.
                            typeMismtachMsg = errorType.msg.asInstanceOf[TypeMismatchMsg]
                            argType != typeMismtachMsg.expected
                        case _: True
                    else: False

        private def cacheTypedArg(arg: untpd.Tree, typerFn: untpd.Tree => Tree, force: Boolean, argType: Type)(using Context): Tree =
            var targ := state.typedArg(arg)
            if (targ == None):
                match untpd.functionWithUnknownParamType(arg):
                case Some(untpd.Function(args, _)) if not force:
                    # If force = false, assume what we know about the parameter types rather than reporting an error.
                    # That way we don't cause a "missing parameter" error in `typerFn(arg)`
                    paramTypes =
                        args.map:
                            case ValDef(_, tpt, _) if not tpt.isEmpty: typer.typedType(tpt).typeOpt
                            case _: WildcardType

                    targ := arg.withType(defn.FunctionNOf(paramTypes, WildcardType))
                case Some(_) if not force: targ := arg.withType(WildcardType)
                case _:
                    targ := typerFn(arg)
                    # TODO: investigate why flow typing is not working on `targ`
                    if ctx.reporter.hasUnreportedErrors:
                        if hasInnerErrors(targ, argType): state.errorArgs += arg
                    else:
                        state.typedArg := state.typedArg.updated(arg, targ)
                        state.errorArgs -= arg
            targ

        def typedArgs(norm: (untpd.Tree, Int) => untpd.Tree = sameTree)(using Context): List[Tree] =
            """ The typed arguments. This takes any arguments already typed using
                `typedArg` into account.

                Arguments are typechecked in the typerState where the FunProto was created.
                However, any constraint changes are also propagated to the currently passed
                context.

                @param norm   a normalization function that is applied to an untyped argument tree
                              before it is typed. The second Int parameter is the parameter index.
            """
            if state.typedArgs.size == args.length: state.typedArgs
            else:
                passedCtx = ctx
                passedTyperState = ctx.typerState
                inContext(protoCtx.withUncommittedTyperState):
                    protoTyperState = ctx.typerState
                    oldConstraint = protoTyperState.constraint

                    args1 =
                        args.mapWithIndexConserve: (arg, idx) =>
                            cacheTypedArg(arg, arg => typer.typed(norm(arg, idx)), force = False, NoType)

                    newConstraint = protoTyperState.constraint
                    if not args1.exists(arg => isUndefined(arg.tpe)): state.typedArgs := args1
                    # We only need to propagate constraints if we typed the arguments in a different
                    # TyperState and if that created additional constraints.
                    if (passedTyperState `ne` protoTyperState) and (oldConstraint `ne` newConstraint):
                        # To respect the pre-condition of `mergeConstraintWith` and keep
                        # `protoTyperState` committable we must ensure that it does not
                        # contain any type variable which don't already exist in the passed
                        # TyperState. This is achieved by instantiating any such type
                        # variable. NOTE: this does not suffice to discard type variables
                        # in ancestors of `protoTyperState`, if this situation ever
                        # comes up, an assertion in TyperState will trigger and this code
                        # will need to be generalized.
                        if protoTyperState.isCommittable:
                            passedConstraint = passedTyperState.constraint

                            newLambdas =
                                newConstraint.domainLambdas.filter: tl =>
                                    not passedConstraint.contains(tl) or passedConstraint.hasConflictingTypeVarsFor(tl, newConstraint)

                            newTvars = newLambdas.flatMap(_.paramRefs).map(newConstraint.typeVarOfParam)
                            args1.foreach(arg => Inferencing.instantiateSelected(arg.tpe, newTvars))
                            # `instantiateSelected` can leave some type variables uninstantiated,
                            # so we maximize them in a second pass.
                            newTvars.foreach:
                                case (tvar: TypeVar) if not tvar.isInstantiated: tvar.instantiate(fromBelow = False)
                                case _: ()
                        passedTyperState.mergeConstraintWith(protoTyperState)(using passedCtx)
                    args1

        def typedArg(arg: untpd.Tree, formal: Type)(using Context): Tree =
            """ Type single argument and remember the unadapted result in `myTypedArg`.
                used to avoid repeated typings of trees when backtracking.
            """
            wideFormal = formal.widenExpr

            argCtx =
                if wideFormal `eq` formal: ctx.retractMode(Mode.InAnnotation)
                else: ctx.retractMode(Mode.InAnnotation).withNotNullInfos(ctx.notNullInfos.retractMutables)

            locked = ctx.typerState.ownedVars

            targ =
                cacheTypedArg(
                    arg,
                    typer.typedUnadapted(_, wideFormal, locked)(using argCtx),
                    force = True,
                    wideFormal
                )

            targ1 = typer.adapt(targ, wideFormal, locked)
            if wideFormal `eq` formal: targ1 else: checkNoWildcardCaptureForCBN(targ1)

        def checkNoWildcardCaptureForCBN(targ1: Tree)(using Context): Tree =
            if hasCaptureConversionArg(targ1.tpe):
                tp = stripCast(targ1).tpe
                errorTree(
                    targ1,
                    em"argument for by-name parameter is not a value\n              |and contains wildcard arguments: {tp}\n              |\n              |Assign it to a val and pass that instead.\n              |"
                )
            else: targ1

        private[ProtoTypes] def typeOfArg(arg: untpd.Tree)(using Context): Type =
            """ The type of the argument `arg`, or `NoType` if `arg` has not been typed before
                or if `arg`'s typing produced a type error.
            """
            t = state.typedArg(arg)
            if (t == None): NoType else: t.tpe

        def cacheArg(arg: untpd.Tree, targ: Tree) =
            """ Cache the typed argument"""
            state.typedArg := state.typedArg.updated(arg, targ)

        def tupledDual: FunProto =
            """ The same proto-type but with all arguments combined in a single tuple"""
            match state.tupledDual:
            case (pt: FunProto): pt
            case _:
                dualArgs =
                    match args:
                    case untpd.Tuple(elems) :: Nil: elems
                    case _: untpd.Tuple(args) :: Nil

                state.tupledDual := new FunProto(dualArgs, resultType)(typer, applyKind)
                tupledDual

        def hasTupledDual: Boolean = state.tupledDual.isInstanceOf[FunProto]
        """ Somebody called the `tupledDual` method of this prototype"""

        def markAsDropped(): Unit =
            """ Cancel the application of this prototype. This can happen for a nullary
                application `f()` if `f` refers to a symbol that exists both in parameterless
                form `def f` and nullary method form `def f()`. A common example for such
                a method is `toString`. If in that case the type in the denotation is
                parameterless, we compensate by dropping the application.
            """
            assert(args.isEmpty)
            state.toDrop := True

        def isDropped: Boolean = state.toDrop
        override def isErroneous(using Context): Boolean = state.typedArgs.tpes.exists(_.isErroneous)

        override def unusableForInference(using Context): Boolean =
            state.typedArgs.exists(_.tpe.unusableForInference)

        override def toString: String = s"FunProto({args `mkString` ","} => {resultType})"
        def map(tm: TypeMap)(using Context): FunProto = derivedFunProto(args, tm(resultType), typer)

        def fold[T](x: T, ta: TypeAccumulator[T])(using Context): T =
            ta(ta.foldOver(x, typedArgs().tpes), resultType)

        override def deepenProto(using Context): FunProto = derivedFunProto(args, resultType.deepenProto)

        override def deepenProtoTrans(using Context): FunProto =
            derivedFunProto(args, resultType.deepenProtoTrans, constrainResultDeep = True)

        override def ignoreSelectionProto(using Context): FunProto =
            derivedFunProto(args, resultType.ignoreSelectionProto)

        override def withContext(newCtx: Context): ProtoType =
            if newCtx `eq` protoCtx: self
            else: new FunProto(args, resType)(typer, applyKind, state)(using newCtx)

        def withApplyKind(applyKind: ApplyKind) =
            if applyKind == self.applyKind: self else: new FunProto(args, resType)(typer, applyKind, state)

    open class FunProtoTyped(args: List[tpd.Tree], resultType: Type)(typer: Typer, applyKind: ApplyKind)(using Context) extends FunProto(args, resultType)(typer, applyKind):
        """ A prototype for expressions that appear in function position

            `[](args): resultType`, where args are known to be typed
        """
        override open def typedArgs(norm: (untpd.Tree, Int) => untpd.Tree)(using Context): List[tpd.Tree] =
            args

        override open def typedArg(arg: untpd.Tree, formal: Type)(using Context): tpd.Tree =
            arg.asInstanceOf[tpd.Tree]

        override open def allArgTypesAreCurrent()(using Context): Boolean = True
        override open def withContext(ctx: Context): FunProtoTyped = self

    abstract case class ViewProto(argType: Type, resType: Type) extends CachedGroundType, ApplyingProto:
        """ A prototype for implicitly inferred views:

              []: argType => resultType
        """
        override def resultType(using Context): Type = resType

        def isMatchedBy(tp: Type, keepConstraint: Boolean)(using Context): Boolean =
            ctx.typer.isApplicableType(tp, argType :: Nil, resultType) or:
                match resType:
                case SelectionProto(selName: TermName, mbrType, _, _, _) as selProto:
                    ctx.typer.hasExtensionMethodNamed(tp, selName, argType, mbrType)
                #.reporting(i"has ext $tp $name $argType $mbrType: $result")
                case _: False

        def derivedViewProto(argType: Type, resultType: Type)(using Context): ViewProto =
            if ((argType `eq` self.argType) and (resultType `eq` self.resultType)): self
            else: ViewProto(argType, resultType)

        override def isErroneous(using Context): Boolean = argType.isErroneous or resType.isErroneous

        override def unusableForInference(using Context): Boolean =
            argType.unusableForInference or resType.unusableForInference

        def map(tm: TypeMap)(using Context): ViewProto = derivedViewProto(tm(argType), tm(resultType))
        def fold[T](x: T, ta: TypeAccumulator[T])(using Context): T = ta(ta(x, argType), resultType)

        override def deepenProto(using Context): ViewProto =
            derivedViewProto(argType, resultType.deepenProto)

        override def deepenProtoTrans(using Context): ViewProto =
            derivedViewProto(argType, resultType.deepenProtoTrans)

    open class CachedViewProto(argType: Type, resultType: Type) extends ViewProto(argType, resultType):
        override open def computeHash(bs: Hashable.Binders): Int = doHash(bs, argType, resultType)

    object ViewProto:
        def apply(argType: Type, resultType: Type)(using Context): ViewProto =
            unique(new CachedViewProto(argType, resultType))

    open class UnapplyFunProto(argType: Type, typer: Typer)(using Context) extends FunProto(untpd.TypedSplice(dummyTreeOfType(argType)(using ctx.source)) :: Nil, WildcardType)(typer, applyKind = ApplyKind.Regular)

    case class PolyProto(targs: List[Tree], resType: Type) extends UncachedGroundType, FunOrPolyProto:
        """ A prototype for expressions [] that are type-parameterized:

              [] [targs] resultType
        """
        override def resultType(using Context): Type = resType

        def canInstantiate(tp: Type)(using Context) =
            match tp.widen:
            case (tp: PolyType): tp.paramNames.length == targs.length
            case _: False

        override def isMatchedBy(tp: Type, keepConstraint: Boolean)(using Context): Boolean =
            canInstantiate(tp) or tp.member(nme.apply).hasAltWith(d => canInstantiate(d.info))

        def derivedPolyProto(targs: List[Tree], resType: Type): PolyProto =
            if ((targs `eq` self.targs) and (resType `eq` self.resType)): self else: PolyProto(targs, resType)

        override def isErroneous(using Context): Boolean = targs.exists(_.tpe.isErroneous)
        override def unusableForInference(using Context): Boolean = targs.exists(_.tpe.unusableForInference)
        def map(tm: TypeMap)(using Context): PolyProto = derivedPolyProto(targs, tm(resultType))

        def fold[T](x: T, ta: TypeAccumulator[T])(using Context): T =
            ta(ta.foldOver(x, targs.tpes), resultType)

        override def deepenProto(using Context): PolyProto = derivedPolyProto(targs, resultType.deepenProto)

        override def deepenProtoTrans(using Context): PolyProto =
            derivedPolyProto(targs, resultType.deepenProtoTrans)

        override def ignoreSelectionProto(using Context): PolyProto =
            derivedPolyProto(targs, resultType.ignoreSelectionProto)

    @sharable object AnyFunctionProto extends UncachedGroundType, MatchAlways:
        """ A prototype for expressions [] that are known to be functions:

              [] _
        """
        override def toString = "AnyFunctionProto"

    @sharable object AnyTypeConstructorProto extends UncachedGroundType, MatchAlways:
        """ A prototype for type constructors that are followed by a type application"""
        override def toString = "AnyTypeConstructorProto"

    extension (pt: Type):
        def isExtensionApplyProto: Boolean =
            match pt:
            case PolyProto(targs, res): res.isExtensionApplyProto
            case FunProto((arg: untpd.TypedSplice) :: Nil, _): arg.isExtensionReceiver
            case _: False

    object PreciseConstrained:
        """ An extractor for Singleton and Precise witness types.

                 Singleton { type Self = T }     returns Some(T, true)
                 Precise { type Self = T }       returns Some(T, false)
        """
        def unapply(tp: Type)(using Context): Option[(Type, Boolean)] =
            match tp.dealias:
            case RefinedType(parent, tpnme.Self, TypeAlias(tp)):
                tsym = parent.typeSymbol
                if tsym == defn.SingletonClass: Some((tp, True))
                else if tsym == defn.PreciseClass: Some((tp, False))
                else: `None`
            case _: `None`

    def constrained(using Context)(tl: TypeLambda, owningTree: untpd.Tree, alwaysAddTypeVars: Boolean, nestingLevel: Int = ctx.nestingLevel): (TypeLambda, List[TypeVar]) =
        """ Add all parameters of given type lambda `tl` to the constraint's domain.
            If the constraint contains already some of these parameters in its domain,
            make a copy of the type lambda and add the copy's type parameters instead.
            Return either the original type lambda, or the copy, if one was made.
            Also, if `owningTree` is non-empty or `alwaysAddTypeVars` is true, add a type variable
            for each parameter.
            @return  The added type lambda, and the list of created type variables.
        """
        state = ctx.typerState
        addTypeVars = alwaysAddTypeVars or not owningTree.isEmpty
        if (tl.isInstanceOf[PolyType]):
            assert(
                not ctx.typerState.isCommittable or addTypeVars,
                s"inconsistent: no typevars were added to committable constraint {state.constraint}"
            )
        # hk type lambdas can be added to constraints without typevars during match reduction
        added = state.constraint.ensureFresh(tl)

        def preciseConstrainedRefs(tp: Type, singletonOnly: Boolean): Set[TypeParamRef] =
            match tp:
            case (tp: MethodType) if tp.isContextualMethod:
                ownBounds =
                    [ref for case PreciseConstrained(ref: TypeParamRef, singleton) in tp.paramInfos if not singletonOnly or singleton]

                ownBounds.toSet ++ preciseConstrainedRefs(tp.resType, singletonOnly)
            case (tp: LambdaType): preciseConstrainedRefs(tp.resType, singletonOnly)
            case _: Set.empty

        def newTypeVars: List[TypeVar] =
            preciseRefs = preciseConstrainedRefs(added, singletonOnly = False)
            added.paramRefs.traverse: paramRef =>
                yield:
                    tvar = TypeVar(paramRef, state, nestingLevel, precise = preciseRefs.contains(paramRef))
                    state.ownedVars += tvar
                    tvar

        tvars = if addTypeVars: newTypeVars else: Nil
        TypeComparer.addToConstraint(added, tvars)
        singletonRefs = preciseConstrainedRefs(added, singletonOnly = True)
        for paramRef in added.paramRefs:
            # Constrain all type parameters [T: Singleton] to T <: Singleton
            if singletonRefs.contains(paramRef): paramRef <:< defn.SingletonType
        (added, tvars)
    end constrained

    def constrained(tl: TypeLambda, owningTree: untpd.Tree)(using Context): (TypeLambda, List[TypeVar]) =
        constrained(
            tl,
            owningTree,
            alwaysAddTypeVars = tl.isInstanceOf[PolyType] and ctx.typerState.isCommittable
        )

    def constrained(tl: TypeLambda)(using Context): List[TypeVar] =
        """  Same as `constrained(tl, EmptyTree, alwaysAddTypeVars = true)`, but returns just the created type vars."""
        constrained(tl, EmptyTree, alwaysAddTypeVars = True)._2

    def instantiateWithTypeVars(tl: TypeLambda)(using Context): Type =
        """ Instantiate `tl` with fresh type variables added to the constraint."""
        tvars = constrained(tl)
        tl.instantiate(tvars)

    def newTypeVar(using Context)(bounds: TypeBounds, name: TypeName = DepParamName.fresh().toTypeName, nestingLevel: Int = ctx.nestingLevel, represents: Type = NoType): TypeVar =
        """ A fresh type variable added to the current constraint.
            @param  bounds        The initial bounds of the variable
            @param  name          The name of the variable, defaults a fresh `DepParamName`
            @param  nestingLevel  See `TypeVar#nestingLevel`
            @param  represents    If it exists, a ParamRef that this TypeVar represents,
                                  to be retrieved using `representedParamRef`.
                                  in the substitution generated by `resultTypeApprox`
            If `represents` exists, it is stored in the result type of the PolyType
            that backs the TypeVar, to be retrieved by `representedParamRef`.
        """
        poly = PolyType(name :: Nil)(pt => bounds :: Nil, pt => represents.orElse(defn.AnyType))
        constrained(poly, untpd.EmptyTree, alwaysAddTypeVars = True, nestingLevel)._2.head

    def representedParamRef(param: TypeParamRef)(using Context): Type =
        """ If `param` was created using `newTypeVar(..., represents = X)`, returns X.
            This is used in:
            - `Inferencing#constrainIfDependentParamRef` to retrieve the dependent function
              parameter for which the variable was substituted.
            - `ConstraintHandling#LevelAvoidMap#legalVar` to retrieve the type variable that was
              avoided in a previous call to `legalVar`.
        """
        match param.binder.resultType:
        case (ref: ParamRef): ref
        case _: NoType

    def newDepTypeVar(ref: TermParamRef)(using Context): TypeVar =
        """ Create a new TypeVar that represents a dependent method parameter singleton `ref`"""
        newTypeVar(
            TypeBounds.upper(AndType(ref.underlying.widenExpr, defn.SingletonClass.typeRef)),
            represents = ref
        )

    def resultTypeApprox(mt: MethodType, wildcardOnly: Boolean = False)(using Context): Type =
        """ The result type of `mt`, where all references to parameters of `mt` are
            replaced by either wildcards or TypeParamRefs.
        """
        if mt.isResultDependent:
            def replacement(ref: TermParamRef) =
                if wildcardOnly or ctx.mode.`is`(Mode.TypevarsMissContext) or not ref.underlying.widenExpr.isValueTypeOrWildcard:
                    WildcardType(ref.underlying.substParams(mt, mt.paramRefs.map(_ => WildcardType)).toBounds)
                else: newDepTypeVar(ref)

            mt.resultType.substParams(mt, mt.paramRefs.map(replacement))
        else: mt.resultType

    def normalize(tp: Type, pt: Type, followIFT: Boolean = True)(using Context): Type =
        """ The normalized form of a type
             - instantiate polymorphic types with fresh type variables in the current constraint
             - skips implicit parameters of methods and functions;
               if result type depends on implicit parameter, replace with wildcard.
             - converts non-dependent method types to the corresponding function types
               unless the expected type is an ApplyingProto or IgnoredProto.
             - dereferences parameterless method types
             - dereferences nullary method types provided the corresponding function type
               is not a subtype of the expected type.
           Note: We need to take account of the possibility of inserting a () argument list in normalization. Otherwise, a type with a
               def toString(): String
           member would not count as a valid solution for ?{toString: String}. This would then lead to an implicit
           insertion, with a nice explosion of inference search because of course every implicit result has some sort
           of toString method. The problem is solved by dereferencing nullary method types if the corresponding
           function type is not compatible with the prototype.
        """
        Stats.record("normalize")
        match tp.widenSingleton:
        case (poly: PolyType): normalize(instantiateWithTypeVars(poly), pt)
        case (mt: MethodType):
            if (mt.isImplicitMethod): normalize(resultTypeApprox(mt, wildcardOnly = True), pt)
            else if (mt.isResultDependent): tp
            else:
                rt = normalize(mt.resultType, pt)
                match pt:
                case (pt: IgnoredProto): tp
                case (pt: ApplyingProto):
                    if (rt `eq` mt.resultType): tp else: mt.derivedLambdaType(mt.paramNames, mt.paramInfos, rt)
                case _:
                    ft = defn.FunctionOf(mt.paramInfos, rt)
                    if mt.paramInfos.nonEmpty or (ft `frozen_<:<` pt): ft else: rt
        case (et: ExprType): normalize(et.resultType, pt)
        case wtp:
            iftp = defn.asContextFunctionType(wtp)
            if iftp.exists and followIFT: normalize(iftp.functionArgInfos.last, pt) else: tp

    def containsTypeParamRef(tp: Type)(using Context): Boolean =
        match tp.stripped:
        case (tr: TypeParamRef): True
        case AppliedType(_, args): args.exists(containsTypeParamRef)
        case _: False

    private def wildApprox(tp: Type, theMap: WildApproxMap | Null, seen: Set[TypeParamRef], internal: Set[TypeLambda])(using Context): Type =
        """ Approximate occurrences of parameter types and uninstantiated typevars
            by wildcard types.
        """
        match tp:
        case (tp: NamedType):  # default case, inlined for speed
            isPatternBoundTypeRef = tp.isInstanceOf[TypeRef] and tp.symbol.isPatternBound

            isImplicitTermRef =
                tp.isInstanceOf[TermRef] and tp.symbol.maybeOwner.isAnonymousFunction and tp.symbol.isParamOrAccessor and tp.symbol.`is`(Flags.Given)
                and containsTypeParamRef(tp.superType)

            if (isPatternBoundTypeRef): WildcardType(tp.underlying.bounds)
            else if (isImplicitTermRef): wildApprox(tp.underlying, theMap, seen, internal)
            else if (tp.symbol.isStatic or (tp.prefix `eq` NoPrefix)): tp
            else: tp.derivedSelect(wildApprox(tp.prefix, theMap, seen, internal))
        case AppliedType(tycon, args) as tp:
            def wildArgs = args.mapConserve(arg => wildApprox(arg, theMap, seen, internal))
            match wildApprox(tycon, theMap, seen, internal):
            case WildcardType(TypeBounds(lo, hi)) if hi.typeParams.hasSameLengthAs(args):
                args1 = wildArgs
                lo1 = if lo.typeParams.hasSameLengthAs(args): lo.appliedTo(args1) else: lo
                WildcardType(TypeBounds(lo1, hi.appliedTo(args1)))
            case WildcardType(_): WildcardType
            case tycon1: tp.derivedAppliedType(tycon1, wildArgs)
        case (tp: RefinedType):
            #[ default case, inlined for speed ]# tp.derivedRefinedType(
                wildApprox(tp.parent, theMap, seen, internal),
                tp.refinedName,
                wildApprox(tp.refinedInfo, theMap, seen, internal)
            )
        case (tp: AliasingBounds): #[ default case, inlined for speed ]# tp.derivedAlias(wildApprox(tp.alias, theMap, seen, internal))
        case (tp: TypeBounds):
            tp.derivedTypeBounds(
                wildApprox(tp.lo, theMap, seen, internal),
                wildApprox(tp.hi, theMap, seen, internal)
            )
        case TypeParamRef(tl, _) as tp if internal.contains(tl): tp
        case TypeParamRef(poly, pnum) as tp:
            def wildApproxBounds(bounds: TypeBounds) =
                if (seen.contains(tp)): WildcardType
                else: WildcardType(wildApprox(bounds, theMap, seen + tp, internal).bounds)

            def unconstrainedApprox = wildApproxBounds(poly.paramInfos(pnum))

            def approxPoly =
                if (ctx.mode.`is`(Mode.TypevarsMissContext)): unconstrainedApprox
                else:
                    match ctx.typerState.constraint.entry(tp):
                    case (bounds: TypeBounds): wildApproxBounds(bounds)
                    case NoType: unconstrainedApprox
                    case inst: wildApprox(inst, theMap, seen, internal)

            approxPoly
        case TermParamRef(mt, pnum):
            WildcardType(TypeBounds.upper(wildApprox(mt.paramInfos(pnum), theMap, seen, internal)))
        case (tp: TypeVar): wildApprox(tp.underlying, theMap, seen, internal)
        case (tp: AndType):
            def approxAnd =
                tp1a = wildApprox(tp.tp1, theMap, seen, internal)
                tp2a = wildApprox(tp.tp2, theMap, seen, internal)
                def wildBounds(tp: Type) = if (tp.isInstanceOf[WildcardType]): tp.bounds else: TypeBounds.upper(tp)
                if (tp1a.isInstanceOf[WildcardType] or tp2a.isInstanceOf[WildcardType]):
                    WildcardType(wildBounds(tp1a) & wildBounds(tp2a))
                else: tp.derivedAndType(tp1a, tp2a)

            approxAnd
        case (tp: OrType):
            def approxOr =
                tp1a = wildApprox(tp.tp1, theMap, seen, internal)
                tp2a = wildApprox(tp.tp2, theMap, seen, internal)
                if (tp1a.isInstanceOf[WildcardType] or tp2a.isInstanceOf[WildcardType]):
                    WildcardType(tp1a.bounds | tp2a.bounds)
                else: tp.derivedOrType(tp1a, tp2a)

            approxOr
        case (tp: SelectionProto):
            tp.derivedSelectionProto(
                tp.name,
                wildApprox(tp.memberProto, theMap, seen, internal),
                NoViewsAllowed,
                tp.nameSpan
            )
        case (tp: ViewProto):
            tp.derivedViewProto(
                wildApprox(tp.argType, theMap, seen, internal),
                wildApprox(tp.resultType, theMap, seen, internal)
            )
        case (tp: FunProto):
            args =
                tp.args.mapconserve: arg =>
                    argTp =
                        match tp.typeOfArg(arg):
                        case NoType: WildcardType
                        case tp: wildApprox(tp, theMap, seen, internal)

                    arg.withType(argTp)

            resTp = wildApprox(tp.resultType, theMap, seen, internal)
            if (args `eq` tp.args) and (resTp `eq` tp.resultType): tp
            else: FunProtoTyped(args, resTp)(ctx.typer, tp.applyKind)
        case (tp: IgnoredProto): WildcardType
        case (_: ThisType) | (_: BoundType): #[ default case, inlined for speed ]# tp
        case (tl: TypeLambda):
            internal1 = internal + tl
            tl.derivedLambdaType(
                paramInfos = tl.paramInfos.mapConserve(wildApprox(_, theMap, seen, internal1).bounds),
                resType = wildApprox(tl.resType, theMap, seen, internal1)
            )
        case AnnotatedType(parent, _) as tp:
            # This case avoids approximating types in the annotation tree, which can
            # cause the type assigner to fail.
            # See #22893 and tests/pos/annot-default-arg-22874.scala.
            parentApprox = wildApprox(parent, theMap, seen, internal)
            if tp.isRefining: WildcardType(TypeBounds.upper(parentApprox)) else: parentApprox
        case _:
            (if (theMap != None and seen.eq(theMap.seen)): theMap else: new WildApproxMap(seen, internal)).mapOver:
                tp

    def wildApprox(tp: Type)(using Context): Type = wildApprox(tp, None, Set.empty, Set.empty)
    @sharable object LhsProto extends UncachedGroundType, MatchAlways

    private[ProtoTypes] class WildApproxMap(val seen: Set[TypeParamRef], val internal: Set[TypeLambda])(using Context) extends TypeMap:
        def apply(tp: Type): Type = wildApprox(tp, self, seen, internal)

    object dummyTreeOfType:
        """ Dummy tree to be used as an argument of a FunProto or ViewProto type"""
        def apply(tp: Type)(using src: SourceFile): Tree =
            untpd.Literal(Constant(None)).withTypeUnchecked(tp)

        def unapply(tree: untpd.Tree): Option[Type] =
            match untpd.unsplice(tree):
            case Literal(Constant(None)) as tree: Some(tree.typeOpt)
            case _: `None`

    private val sameTree = (t: untpd.Tree, n: Int) => t
