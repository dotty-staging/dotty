# package dotty.tools
# package dotc
# package typer
from core import *
from ast import *
from ast.Trees import *
from StdNames import *
from Contexts import *
from Symbols import *
from Types import *
from SymDenotations import *
from Names import *
from NameOps import *
from Flags import *
from Decorators import *
from ProtoTypes import *
from ContextOps import *
from util.Spans import *
from util import SrcPos
from collection.mutable import ListBuffer
from ErrorReporting import errorTree
from config import Feature

trait Deriving:
    """ A typer mixin that implements type class derivation functionality"""
    val self: Typer

    class Deriver(cls: ClassSymbol, codePos: SrcPos)(using Context):
        """ A helper class to derive type class instances for one class or object
            @param  cls      The class symbol of the class or object with a `derives` clause
            @param  codePos  The default position that should be given to generic
                             synthesized infrastructure code that is not connected with a
                             `derives` instance.
        """
        private val synthetics = ListBuffer.empty[(tpd.Tree, Symbol)]
        """ A buffer for synthesized symbols for type class instances, with what user asked to synthesize."""

        private enum TypeClassShape:
            case Applied(typeClassType: Type)
            """ `TC[X]`"""

            case SelfBased(typeClassType: Type)
            """ `X is TC`, i.e. `TC { type Self = X }`"""

            def paramBounds(using Context): Type =
                match self:
                case Applied(tc): tc.classSymbol.typeParams.head.info
                case SelfBased(tc): tc.member(tpnme.Self).info

            def instance(args: List[Type])(using Context): Type =
                match self:
                case Applied(tc): tc.appliedTo(args)
                case SelfBased(tc): RefinedType(tc, tpnme.Self, TypeAlias(args.head))

        private def underlyingClassRef(tp: Type): Type =
            """ A version of Type#underlyingClassRef that works also for higher-kinded types"""
            match tp:
            case (tp: TypeRef) if tp.symbol.isClass: tp
            case (tp: TypeRef) if tp.symbol.isAbstractOrParamType: NoType
            case (tp: TermRef): NoType
            case (tp: TypeProxy): underlyingClassRef(tp.superType)
            case _: NoType

        private def addDerivedInstance(derived: tpd.Tree, clsName: Name, info: Type, pos: SrcPos): Unit =
            """ Enter type class instance with given name and info in current scope, provided
                an instance with the same name does not exist already.
                @param  reportErrors  Report an error if an instance with the same name exists already
            """
            val instanceName = termName("derived$" + clsName.toString)
            if (ctx.denotNamed(instanceName).exists):
                report.error(em"duplicate type class derivation for {clsName}", pos)
            else:
                # If we set the Synthetic flag here widenGiven will widen too far and the
                # derived instance will have too low a priority to be selected over a freshly
                # derived instance at the summoning site.
                val flags = if info.isInstanceOf[MethodOrPoly]: GivenMethod else: Given | Lazy
                val sym = newSymbol(ctx.owner, instanceName, flags, info, coord = pos.span).entered
                synthetics += (derived, sym)

        private def processDerivedInstance(derived: untpd.Tree): Unit =
            """ Check derived type tree `derived` for the following well-formedness conditions:
                (1) It must be a class type with a stable prefix (@see checkClassTypeWithStablePrefix)

                (2) It must belong to one of the following three categories:
                    (a) a single parameter type class with a parameter which matches the kind of
                        the deriving ADT
                    (b) a single parameter type class with a parameter of kind * and an ADT with
                        one or more type parameter of kind *
                    (c) the CanEqual type class

                    See detailed descriptions in deriveSingleParameter and deriveCanEqual below.

                If it passes the checks, enter a type class instance for it in the current scope.

                See test run/typeclass-derivation2, run/poly-kinded-derives, pos/derive-eq
                and run/self-type-class-derives for examples that spell out what would be generated.

                Note that the name of the derived method contains the name in the derives clause, not
                the underlying class name. This allows one to disambiguate derivations of type classes
                that have the same name but different prefixes through selective aliasing.
            """
            val originalTypeClassTree = typedAheadType(derived, AnyTypeConstructorProto)
            val originalTypeClassType = originalTypeClassTree.tpe
            val underlyingClassType = underlyingClassRef(originalTypeClassType)

            val typeClassType =
                checkClassType(
                    underlyingClassType.orElse(originalTypeClassType),
                    derived.srcPos,
                    traitReq = False,
                    stablePrefixReq = True
                )

            val typeClass = typeClassType.classSymbol
            val typeClassParams = typeClass.typeParams
            val typeClassArity = typeClassParams.length

            def sameParamKinds(xs: List[ParamInfo], ys: List[ParamInfo]): Boolean =
                xs.corresponds(ys)((x, y) => x.paramInfo.hasSameKindAs(y.paramInfo))

            def cannotBeUnified =
                report.error(
                    em"{cls.name} cannot be unified with the type argument of {typeClass.name}",
                    derived.srcPos
                )

            def addInstance(derivedParams: List[TypeSymbol], evidenceParamInfos: List[List[Type]], instanceTypes: List[Type], shape: TypeClassShape): Unit =
                val resultType = shape.instance(instanceTypes)

                val monoInfo =
                    if evidenceParamInfos.isEmpty: resultType
                    else: ImplicitMethodType(evidenceParamInfos.map(shape.instance), resultType)

                val derivedInfo =
                    if derivedParams.isEmpty: monoInfo else: PolyType.fromParams(derivedParams, monoInfo)

                addDerivedInstance(
                    originalTypeClassTree,
                    originalTypeClassType.typeSymbol.name,
                    derivedInfo,
                    derived.srcPos
                )

            def deriveSingleParameter(shape: TypeClassShape): Unit =
                # Single parameter type classes ... (a) and (b) above
                #
                # Self-based type classes, i.e. type classes of the form
                #
                #     trait TC:
                #       type Self  // or type Self[T] etc.
                #
                # follow the same rules, with the kind of `Self` in place of the kind of
                # the type parameter, and `X is TC` (aka `TC { type Self = X }`) in place of `TC[X]`.
                #
                # (a) ADT and type class parameters overlap on the right and have the
                #     same kinds at the overlap.
                #
                #     Examples:
                #
                #     Type class: TC[F[T, U]]
                #
                #     ADT: C[A, B, C, D]         (C, D have same kinds as T, U)
                #
                #          given derived$TC[a, b]: TC[[t, u] =>> C[a, b, t, u]]
                #
                #     ADT: C[A, B, C]            (B, C have same kinds at T, U)
                #
                #          given derived$TC   [a]: TC[[t, u] =>>    C[a, t, u]]
                #
                #     ADT: C[A, B]               (A, B have same kinds at T, U)
                #
                #          given derived$TC      : TC[              C         ]  // a "natural" instance
                #
                #     ADT: C[A]                  (A has same kind as U)
                #
                #          given derived$TC      : TC[[t, u] =>>    C[      u]]
                #
                # (b) The type class and all ADT type parameters are of kind *
                #
                #     In this case the ADT has at least one type parameter of kind *,
                #     otherwise it would already have been covered as a "natural" case
                #     for a type class of the form F[_].
                #
                #     The derived instance has a type parameter and a given for
                #     each of the type parameters of the ADT,
                #
                #     Example:
                #
                #     Type class: TC[T]
                #
                #     ADT: C[A, B, C]
                #
                #          given derived$TC[a, b, c] given TC[a], TC[b], TC[c]: TC[a, b, c]
                #
                #     This, like the derivation for CanEqual, is a special case of the
                #     earlier more general multi-parameter type class model for which
                #     the heuristic is typically a good one.

                val typeClassParamInfos = shape.paramBounds.typeParams
                val instanceArity = typeClassParamInfos.length
                val clsType = cls.typeRef
                val clsParams = cls.typeParams
                val clsParamInfos = clsType.typeParams
                val clsArity = clsParamInfos.length
                val alignedClsParamInfos = clsParamInfos.takeRight(instanceArity)
                val alignedTypeClassParamInfos = typeClassParamInfos.takeRight(alignedClsParamInfos.length)
                if ((instanceArity == clsArity or instanceArity > 0) and sameParamKinds(alignedClsParamInfos, alignedTypeClassParamInfos)):
                    # case (a) ... see description above
                    val derivedParams = clsParams.dropRight(instanceArity)

                    val instanceType =
                        if (instanceArity == clsArity): clsType.etaExpand
                        else:
                            val derivedParamTypes = derivedParams.map(_.typeRef)
                            HKTypeLambda(typeClassParamInfos.map(_.paramName))(
                                tl => typeClassParamInfos.map(_.paramInfo.bounds),
                                tl => clsType.appliedTo(derivedParamTypes ++ tl.paramRefs.takeRight(clsArity))
                            )

                    addInstance(derivedParams, Nil, List(instanceType), shape)
                else if (instanceArity == 0 and not clsParams.exists(_.info.isLambdaSub)):
                    # case (b) ... see description above
                    val instanceType = clsType.appliedTo(clsParams.map(_.typeRef))
                    val evidenceParamInfos = clsParams.map(param => List(param.typeRef))
                    addInstance(clsParams, evidenceParamInfos, List(instanceType), shape)
                else: cannotBeUnified

            def deriveCanEqual: Unit =
                # Specific derives rules for the CanEqual type class ... (c) above
                #
                # This has been extracted from the earlier more general multi-parameter
                # type class model. Modulo the assumptions below, the implied semantics
                # are reasonable defaults.
                #
                # Assumptions:
                # 1. Type params of the deriving class correspond to all and only
                # elements of the deriving class which are relevant to equality (but:
                # type params could be phantom, or the deriving class might have an
                # element of a non-CanEqual type non-parametrically).
                #
                # 2. Type params of kinds other than * can be assumed to be irrelevant to
                # the derivation (but: eg. Foo[F[_]](fi: F[Int])).
                #
                # Are they reasonable? They cover some important cases (eg. Tuples of all
                # arities). derives CanEqual is opt-in, so if the semantics don't match those
                # appropriate for the deriving class the author of that class can provide
                # their own instance in the normal way. That being so, the question turns
                # on whether there are enough types which fit these semantics for the
                # feature to pay its way.

                # Procedure:
                # We construct a two column matrix of the deriving class type parameters
                # and the CanEqual type class parameters.
                #
                # Rows: parameters of the deriving class
                # Columns: parameters of the CanEqual type class (L/R)
                #
                # Running example: type class: class CanEqual[L, R], deriving class: class A[T, U, V]
                # clsParamss =
                #     T_L  T_R
                #     U_L  U_R
                #     V_L  V_R
                val clsParamss: List[List[TypeSymbol]] =
                    cls.typeParams.map: tparam =>
                        typeClassParams.map: tcparam =>
                            tparam.copy(name = s"{tparam.name}_$_{tcparam.name}".toTypeName).asInstanceOf[TypeSymbol]

                # Retain only rows with L/R params of kind * which CanEqual can be applied to.
                # No pairwise evidence will be required for params of other kinds.
                val firstKindedParamss =
                    clsParamss.filter:
                        case param :: _: not param.info.isLambdaSub
                        case _: False

                # The types of the required evidence parameters. In the running example:
                # CanEqual[T_L, T_R], CanEqual[U_L, U_R], CanEqual[V_L, V_R]
                val evidenceParamInfos = [row.map(_.typeRef) for row in firstKindedParamss]

                # The class instances in the result type. Running example:
                #   A[T_L, U_L, V_L], A[T_R, U_R, V_R]
                val instanceTypes =
                    [cls.typeRef.appliedTo(clsParamss.map(row => row(n).typeRef)) for n in List.range(0, typeClassArity)]

                # CanEqual[A[T_L, U_L, V_L], A[T_R, U_R, V_R]]
                addInstance(
                    clsParamss.flatten,
                    evidenceParamInfos,
                    instanceTypes,
                    TypeClassShape.Applied(typeClassType)
                )

            if (typeClassArity == 1): deriveSingleParameter(TypeClassShape.Applied(typeClassType))
            else if (typeClass == defn.CanEqualClass): deriveCanEqual
            else if (typeClassArity == 0):
                if Feature.enabled(Feature.modularity) and typeClassType.member(tpnme.Self).symbol.isAbstractOrParamType:
                    deriveSingleParameter(TypeClassShape.SelfBased(typeClassType))
                else:
                    report.error(
                        em"type {typeClass.name} in derives clause of {cls.name} has no type parameters",
                        derived.srcPos
                    )
            else: cannotBeUnified

        def enterDerived(derived: List[untpd.Tree]) = derived.foreach(processDerivedInstance(_))
        """ Create symbols for derived instances and infrastructure,
            append them to `synthetics` buffer, and enter them into class scope.
            Also, add generic instances if needed.
        """

        def syntheticDefs: List[tpd.Tree] =
            """ The synthesized type class instance definitions"""
            from tpd import *

            def typeclassInstance(sym: Symbol)(using Context): List[List[tpd.Tree]] => tpd.Tree =
                """ The type class instance definition with symbol `sym`"""
                (paramRefss: List[List[tpd.Tree]]) =>
                    val (tparamRefs, vparamRefss) = splitArgs(paramRefss)
                    val tparamTypes = tparamRefs.tpes
                    val tparams = tparamTypes.map(_.typeSymbol.asType)
                    val vparams = if (vparamRefss.isEmpty): Nil else: vparamRefss.head.map(_.symbol.asTerm)
                    tparams.foreach(ctx.enter(_))
                    vparams.foreach(ctx.enter(_))

                    def instantiated(info: Type): Type =
                        match info:
                        case (info: PolyType): instantiated(info.instantiate(tparamTypes))
                        case (info: MethodType): info.instantiate(vparams.map(_.termRef))
                        case info: info.widenExpr

                    def companionRef(tp: Type): TermRef =
                        match tp:
                        case TypeRef(prefix, _) as tp if tp.symbol.isClass:
                            prefix.select(tp.symbol.companionModule).asInstanceOf[TermRef]
                        case (tp: TypeProxy): companionRef(tp.superType)

                    val resultType = instantiated(sym.info)
                    val companion = companionRef(resultType)
                    val module = untpd.ref(companion).withSpan(sym.span)
                    val rhs = untpd.Select(module, nme.derived)
                    val derivedMember = companion.member(nme.derived)
                    if not companion.termSymbol.exists:
                        errorTree(
                            rhs,
                            em"{resultType} cannot be derived since {resultType.typeSymbol} has no companion object"
                        )
                    else if hasExplicitParams(derivedMember.symbol):
                        errorTree(
                            rhs,
                            em"derived instance {resultType} failed to generate:\n            |method `derived` from object {module} takes explicit term parameters"
                        )
                    else: typed(rhs, resultType)
            end typeclassInstance

            # checks whether any of the params of 'sym' is explicit
            def hasExplicitParams(sym: Symbol) =
                not:
                    sym.paramSymss.flatten.forall: sym =>
                        sym.isType or sym.`is`(Flags.Given) or sym.`is`(Flags.Implicit)

            def syntheticDef(sym: Symbol): Tree =
                inContext(ctx.fresh.setOwner(sym).setNewScope):
                    if sym.`is`(Method): tpd.DefDef(sym.asTerm, typeclassInstance(sym))
                    else: tpd.ValDef(sym.asTerm, typeclassInstance(sym)(Nil))

            synthetics.map((t, s) => syntheticDef(s).withAttachment(Deriving.OriginalTypeClass, t)).toList

        def finalize(stat: tpd.TypeDef): tpd.Tree =
            val Template(_, _, _, _) as templ = (stat.rhs: @unchecked)
            tpd.cpy.TypeDef(stat)(rhs = tpd.cpy.Template(templ)(body = templ.body ++ syntheticDefs))

object Deriving:
    from dotty.tools.dotc.util import Property

    val OriginalTypeClass = Property.StickyKey[tpd.Tree]
    """ Attachment holding the name of a type class as written by the user."""
