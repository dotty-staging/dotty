# package dotty.tools
# package dotc
# package typer
from .core import *
from .core.TypeErrors import CyclicReference, TypeError
from .ast import *
from .Contexts import *
from .Types import *
from .Flags import *
from .Names import *
from .StdNames import *
from .Symbols import *
from .Trees import *
from .ProtoTypes import *
from .Scopes import *
from .CheckRealizable import *
from .ErrorReporting import errorTree
from .util.Spans import Span
from .Phases import refchecksPhase
from .Constants import Constant
from .util import SrcPos
from .util.Spans import Span
from .rewrites.Rewrites import patch
from .inlines import Inlines
from .Decorators import *
from .ErrorReporting import err, errorType
from .config.Printers import typr, patmatch
from .NameKinds import DefaultGetterName
from .NameOps import *
from .SymDenotations import NoCompleter, NoDenotation
from .Applications import UnapplyArgs
from .Inferencing import isFullyDefined, ForceDegree
from .transform.patmat.SpaceEngine import isIrrefutable, isIrrefutableQuotePattern
from .transform.ValueClasses import underlyingOfValueClass
from .config import Feature
from .Feature import sourceVersion, modularity
from .config.SourceVersion import *
from .config import MigrationVersion
from .printing.Formatting import hlAsKeyword
from .cc import RetainingAnnotation
from .cc.CaptureOps import isCaptureChecking, isRetainsLike, isDisallowedInCapset
from .cc.Mutability import isUpdateMethod
from .collection import mutable
from .reporting import *
from .reporting.messages import AbstractMemberMayNotHaveModifier, AbstractOverrideOnlyInTraits, AlreadyDefined, CannotExtendAnyVal, CannotHaveSameNameAs, CantInstantiateAbstractClassOrTrait, ClassCannotExtendEnum, DoesNotConformToBound, DoesNotConformToSelfTypeCantBeInstantiated, DoubleDefinition, EnumMayNotBeValueClasses, IllegalCyclicTypeReference, IllegalErasedDef, ImportedTwice, MatchableWarning, MissingTypeParameterFor, MissingTypeParameterInTypeApp, ModifierNotAllowedForDefinition, NativeMembersMayNotHaveImplementation, NonNamedArgumentInJavaAnnotation, NotAMember, NotAPath, NotClassType, OnlyClassesCanBeAbstract, OnlyClassesCanHaveDeclaredButUndefinedMembers, OverrideClass, ParamsNoInline, RedundantModifier, TailrecNotApplicable, TargetNameOnTopLevelClass, TraitIsExpected, TraitMayNotDefineNativeMethod, TraitsMayNotBeFinal, TypesAndTraitsCantBeImplicit, UnimportedAndImported, UnreducibleApplication, ValueClassCannotExtendAliasOfAnyVal, ValueClassNeedsOneValParam, ValueClassParameterMayNotBeAVar, ValueClassParameterMayNotBeCallByName, ValueClassesMayNotBeAbstract, ValueClassesMayNotBeContainted, ValueClassesMayNotContainInitalization, ValueClassesMayNotDefineASecondaryConstructor, ValueClassesMayNotDefineInner, ValueClassesMayNotDefineNonParameterField, ValueClassesMayNotWrapAnotherValueClass
from .report import Severity
from .Annotations import ExperimentalAnnotation

object Checking:
    from .tpd import *

    private def showInferred(msg: Message, app: Type, tpt: Tree)(using Context): Message =
        """ Add further information for error messages involving applied types if the
            type is inferred:
             1. the full inferred type is a TypeTree node
             2. the applied type causing the error, if different from (1)
        """
        if tpt.isInstanceOf[TypeTree]:
            def subPart = if app `eq` tpt.tpe: "" else: i" subpart {app} of"
            msg.append(i" in{subPart} inferred type {tpt}").appendExplanation:
                "\n\nTo fix the problem, provide an explicit type."
        else: msg

    def checkBounds(args: List[tpd.Tree], boundss: List[TypeBounds], instantiate: (Type, List[Type]) => Type, app: Type = NoType, tpt: Tree = EmptyTree)(using Context): Unit =
        """ A general checkBounds method that can be used for TypeApply nodes as
            well as for AppliedTypeTree nodes. Also checks that type arguments to
            *-type parameters are fully applied.
            @param tpt  If bounds are checked for an AppliedType, the type tree representing
                        or (in case it is inferred) containing the type.
            See TypeOps.boundsViolations for an explanation of the first four parameters.
        """
        if not isCaptureChecking:
            args.lazyZip(boundss).foreach: (arg, bound) =>
                if not bound.isLambdaSub and not arg.tpe.hasSimpleKind:
                    errorTree(arg, showInferred(MissingTypeParameterInTypeApp(arg.tpe), app, tpt))
        for (arg, which, bound) in TypeOps.boundsViolations(args, boundss, instantiate, app):
            report.error(showInferred(DoesNotConformToBound(arg.tpe, which, bound), app, tpt), arg.srcPos.focus)

    def checkBounds(args: List[tpd.Tree], tl: TypeLambda)(using Context): Unit =
        """ Check that type arguments `args` conform to corresponding bounds in `tl`
            Note: This does not check the bounds of AppliedTypeTrees. These
            are handled by method checkAppliedType below.
        """
        checkBounds(args, tl.paramInfos, _.substParams(tl, _))

    def checkGoodBounds(sym: Symbol)(using Context): Boolean =
        bad = findBadBounds(sym.typeRef)
        if bad.exists: report.error(em"{sym} has possibly conflicting bounds {bad}", sym.srcPos)
        not bad.exists

    private def findBadBounds(tp: Type)(using Context): Type =
        """ If `tp` dealiases to a typebounds L..H where not L <:< H
            return the potentially conflicting bounds, otherwise return NoType.
        """
        match tp.dealias:
        case (tp: TypeRef): findBadBounds(tp.info)
        case TypeBounds(lo, hi) as tp if not (lo <:< hi): tp
        case _: NoType

    def checkAppliedType(tree: AppliedTypeTree, tpt: Tree = EmptyTree)(using Context): Unit =
        """ Check applied type trees for well-formedness. This means
             - all arguments are within their corresponding bounds
             - if type is a higher-kinded application with wildcard arguments,
               check that it or one of its supertypes can be reduced to a normal application.
               Unreducible applications correspond to general existentials, and we
               cannot handle those.
            @param tree The applied type tree to check
            @param tpt  If `tree` is synthesized from a type in a TypeTree,
                        the original TypeTree, or EmptyTree otherwise.
        """
        val AppliedTypeTree(tycon, args) = tree
        # If `args` is a list of named arguments, return corresponding type parameters,
        # otherwise return type parameters unchanged
        tparams = tycon.tpe.typeParams
        bounds = tparams.map(_.paramInfoAsSeenFrom(tree.tpe).bounds)

        def instantiate(bound: Type, args: List[Type]) =
            match tparams:
            case LambdaParam(lam, _) :: _: HKTypeLambda.fromParams(tparams, bound).appliedTo(args)
            case _: bound  # paramInfoAsSeenFrom already took care of instantiation in this case

        # conversion, may contain AnyKind as arguments
        if not ctx.mode.`is`(Mode.Pattern) and tycon.symbol != defn.TypeBoxClass:  # no bounds checking in patterns  # TypeBox types are generated for capture
            checkBounds(args, bounds, instantiate, tree.tpe, tpt)

        def checkWildcardApply(tp: Type): Unit =
            match tp:
            case AppliedType(tycon, _) as tp:
                if tp.isUnreducibleWild:
                    report.errorOrMigrationWarning(
                        showInferred(UnreducibleApplication(tycon), tp, tpt),
                        tree.srcPos,
                        MigrationVersion.Scala2to3
                    )
            case _: ()

        def checkValidIfApply(using Context): Unit =
            checkWildcardApply(tycon.tpe.appliedTo(args.map(_.tpe)))

        withMode(Mode.AllowLambdaWildcardApply)(checkValidIfApply)

    def checkAppliedTypesIn(tpt: TypeTree)(using Context): Unit =
        """ Check all applied type trees in inferred type `tpt` for well-formedness"""
        ctx.handleRecursive("checking applied types in", tpt, tpt):
            checker =
                new TypeTraverser:
                    def traverse(tp: Type) =
                        match tp.normalized:
                        case AppliedType(tycon, argTypes) as tp:
                            if not (isCaptureChecking and defn.MatchCase.isInstance(tp)):
                                # Don't check match type cases under cc. For soundness it's enough
                                # to check bounds in reduced match types.
                                # See tuple-ops.scala and tuple-ops-2.scala for examples that would fail otherwise.
                                # Don't check bounds in Java units that refer to Java type constructors.
                                # Scala is not obliged to do Java type checking and in fact i17763 goes wrong
                                # if we attempt to check bounds of F-bounded mutually recursive Java interfaces.
                                # Do check all bounds in Scala units and those bounds in Java units that
                                # occur in applications of Scala type constructors.

                                # When capture checking, types that are not themselves capture-checked
                                # are exempted. Since the type constructor could not foresee possible
                                # capture sets, it's better to be lenient for backwards compatibility.
                                if not (tycon.typeSymbol.`is`(JavaDefined) and ctx.compilationUnit.isJava) and (not isCaptureChecking or tycon.typeSymbol.`is`(CaptureChecked)):
                                    checkAppliedType(
                                        untpd.AppliedTypeTree(TypeTree(tycon), argTypes.map(TypeTree(_))).withType(tp).withSpan(tpt.span.toSynthetic),
                                        tpt
                                    )
                                traverseChildren(tp)
                        case _: traverseChildren(tp)

            checker.traverse(tpt.tpe)

    def checkNoWildcard(tree: Tree)(using Context): Tree =
        match tree.tpe:
        case (tpe: TypeBounds): errorTree(tree, em"no wildcard type allowed here")
        case _: tree

    def preCheckKind(arg: Tree, paramBounds: Type)(using Context): Tree =
        """ Check that kind of `arg` has the same outline as the kind of paramBounds.
            E.g. if `paramBounds` has kind * -> *, `arg` must have that kind as well,
            and analogously for all other kinds. This kind checking does not take into account
            variances or bounds. The more detailed kind checking is done as part of checkBounds in PostTyper.
            The purpose of preCheckKind is to do a rough test earlier in Typer,
            in order to prevent scenarios that lead to self application of
            types. Self application needs to be avoided since it can lead to stack overflows.
            Test cases are neg/i2771.scala and neg/i2771b.scala.
            A NoType paramBounds is used as a sign that checking should be suppressed.
        """
        if (arg.tpe.widen.isRef(defn.NothingClass) or not paramBounds.exists or arg.tpe.hasSameKindAs(paramBounds.bounds.hi)):
            arg
        else:
            errorTree(arg, em"Type argument {arg.tpe} does not have the same kind as its bound {paramBounds}")

    def preCheckKinds(args: List[Tree], paramBoundss: List[Type])(using Context): List[Tree] =
        args1 = args.zipWithConserve(paramBoundss)(preCheckKind)
        args1 ++ args.drop(paramBoundss.length)
        # add any arguments that do not correspond to a parameter back,
        # so the wrong number of parameters is reported afterwards.

    def checkInstantiable(tp: Type, srcTp: Type, pos: SrcPos)(using Context): Unit =
        """ Check that `tp` refers to a nonAbstract class
            and that the instance conforms to the self type of the created class.
        """
        match tp.underlyingClassRef(refinementOK = Feature.enabled(modularity)):
        case (tref: TypeRef):
            cls = tref.symbol
            if (cls.isOneOf(AbstractOrTrait)):
                srcCls = srcTp.underlyingClassRef(refinementOK = False).typeSymbol
                report.error(CantInstantiateAbstractClassOrTrait(srcCls, isTrait = srcCls.`is`(Trait)), pos)
            if not cls.`is`(Module):
                # Create a synthetic singleton type instance, and check whether
                # it conforms to the self type of the class as seen from that instance.
                stp = SkolemType(tp)
                selfType = cls.declaredSelfTypeAsSeenFrom(stp)
                if selfType.exists and not (stp <:< selfType):
                    report.error(DoesNotConformToSelfTypeCantBeInstantiated(tp, selfType), pos)
        case _: ()

    def checkRealizable(tp: Type, pos: SrcPos, what: String = "path")(using Context): Unit =
        """ Check that type `tp` is realizable."""
        rstatus = realizability(tp)
        if (rstatus `ne` Realizable):
            report.errorOrMigrationWarning(
                em"{tp} is not a legal {what}\nsince it{rstatus.msg}",
                pos,
                MigrationVersion.Scala2to3
            )

    def checkTraitInheritance(parent: Symbol, cls: ClassSymbol, pos: SrcPos)(using Context): Unit =
        """ Given a parent `parent` of a class `cls`, if `parent` is a trait check that
            the superclass of `cls` derived from the superclass of `parent`.

            An exception is made if `cls` extends `Any`, and `parent` is `java.io.Serializable`
            or `java.lang.Comparable`. These two classes are treated by Scala as universal
            traits. E.g. the following is OK:

                ... extends Any with java.io.Serializable

            The standard library relies on this idiom.
        """
        match parent:
        case (parent: ClassSymbol) if parent.`is`(Trait):
            psuper = parent.superClass
            csuper = cls.superClass

            ok =
                csuper.derivesFrom(psuper)
                or parent.`is`(JavaDefined) and csuper == defn.AnyClass and (parent == defn.JavaSerializableClass or parent == defn.ComparableClass)

            if (not ok):
                report.error(
                    em"illegal trait inheritance: super{csuper} does not derive from {parent}'s super{psuper}",
                    pos
                )
        case _: ()

    open class CheckNonCyclicMap(sym: Symbol, reportErrors: Boolean)(using Context) extends TypeMap:
        """ A type map which checks that the only cycles in a type are F-bounds
            and that protects all F-bounded references by LazyRefs.
        """
        private val locked = mutable.Set.empty[TypeRef]
        """ Set of type references whose info is currently checked"""

        private var nestedCycleOK := False
        """ Are cycles allowed within nested refinedInfos of currently checked type?"""

        private var cycleOK := False
        """ Are cycles allowed within currently checked type?"""

        var where: String := ""
        """ A diagnostic output string that indicates the position of the last
            part of a type bounds checked by checkInfo. Possible choices:
            alias, lower bound, upper bound.
        """

        var lastChecked: Type := NoType
        """ The last type top-level type checked when a CyclicReference occurs."""

        private def checkPart(tp: Type, w: String) =
            try: apply(tp)
            finally:
                where := w
                lastChecked := tp

        private def checkUpper(tp: Type, w: String) =
            saved = nestedCycleOK
            nestedCycleOK := True
            try: checkPart(tp, w)
            finally: nestedCycleOK := saved

        open def checkInfo(tp: Type): Type =
            """ Check info `tp` for cycles. Throw CyclicReference for illegal cycles,
                break direct cycle with a LazyRef for legal, F-bounded cycles.
            """
            match tp:
            case TypeAlias(alias) as tp:
                lo1 = atVariance(-1)(checkPart(alias, "alias"))
                hi1 = checkUpper(alias, "alias")
                if lo1 `eq` hi1: tp.derivedAlias(lo1) else: tp.derivedTypeBounds(lo1, hi1)
            case MatchAlias(alias) as tp: tp.derivedAlias(atVariance(0)(checkUpper(alias, "match")))
            case TypeBounds(lo, hi) as tp:
                tp.derivedTypeBounds(atVariance(-1)(checkPart(lo, "lower bound")), checkUpper(hi, "upper bound"))
            case _: tp

        private def apply(tp: Type, cycleOK: Boolean, nestedCycleOK: Boolean): Type =
            savedCycleOK = self.cycleOK
            savedNestedCycleOK = self.nestedCycleOK
            self.cycleOK := cycleOK
            self.nestedCycleOK := nestedCycleOK
            try: apply(tp)
            finally:
                self.cycleOK := savedCycleOK
                self.nestedCycleOK := savedNestedCycleOK

        open def apply(tp: Type): Type =
            match tp:
            case (tp: TermRef):
                self(tp.info)
                mapOver(tp)
            case RefinedType(parent, name, rinfo) as tp:
                tp.derivedRefinedType(self(parent), name, self(rinfo, nestedCycleOK, nestedCycleOK))
            case (tp: RecType): tp.rebind(self(tp.parent))
            case (tp: LazyRef): tp
            case TypeRef(pre, _) as tp:
                try:
                    # A prefix is interesting if it might contain (transitively) a reference
                    # to symbol `sym` itself. We only check references with interesting
                    # prefixes for cycles. This pruning is done in order not to force
                    # global symbols when doing the cyclicity check.
                    def isInteresting(prefix: Type): Boolean =
                        match prefix.stripTypeVar:
                        case NoPrefix: True
                        case (prefix: ThisType):  # sym reachable through outer references  # sym reachable through member references
                            sym.owner.isClass and (prefix.cls.isContainedIn(sym.owner) or sym.owner.isContainedIn(prefix.cls))
                        case (prefix: NamedType):
                            not sym.`is`(Private) and prefix.derivesFrom(sym.owner) or:
                                pcls = prefix.symbol.moduleClass
                                if pcls.isStaticOwner: pcls.span.exists and pcls.defRunId == ctx.runId  # cheaper approximation to isDefinedInCurrentRun
                                else: isInteresting(prefix.prefix)
                        case SuperType(thistp, _): isInteresting(thistp)
                        case AndType(tp1, tp2): isInteresting(tp1) or isInteresting(tp2)
                        case OrType(tp1, tp2): isInteresting(tp1) and isInteresting(tp2)
                        case (_: RefinedOrRecType) | (_: AppliedType): True
                        case (tp: AnnotatedType): isInteresting(tp.parent)
                        case _: False

                    if isInteresting(pre):
                        CyclicReference.trace(i"explore {tp.symbol} for cyclic references"):
                            nestedCycleOkInPrefix =
                                # generated symbols like primary constructor may not have JavaDefined,
                                # even when the corresponding file is java - also check the owner
                                if sym.`is`(JavaDefined) or sym.maybeOwner.`is`(JavaDefined): nestedCycleOK else: False

                            pre1 = atVariance(variance `max` 0)(self(pre, False, nestedCycleOkInPrefix))
                            if locked.contains(tp) or tp.symbol.infoOrCompleter.isInstanceOf[NoCompleter] and tp.symbol == sym:
                                raise CyclicReference(tp.symbol)
                            locked += tp
                            try:  # skip checking info (and avoid forcing the symbol with .isOpaqueAlias/etc)
                                if tp.symbol.infoOrCompleter.isInstanceOf[NoCompleter]: ()
                                else if tp.symbol.isOpaqueAlias: checkInfo(TypeAlias(tp.translucentSuperType))
                                else if not tp.symbol.isClass: checkInfo(tp.info)
                            finally: locked -= tp
                            tp.withPrefix(pre1)
                    else: tp
                except CyclicReference as ex:
                    report.debuglog(i"cycle detected for {tp}, {nestedCycleOK}, {cycleOK}")
                    if (cycleOK): LazyRef.of(tp)
                    else if (reportErrors): raise ex
                    else: tp
            case _: mapOver(tp)

        override open def mapArg(arg: Type, tparam: ParamInfo): Type =
            varianceDiff = variance != tparam.paramVarianceSign
            atVariance(variance * tparam.paramVarianceSign):
                # Using tests/pos/i22257.scala as an example,
                # if we consider FP's lower-bound of Fixed[Node]
                # than `Node` is a type argument in contravariant
                # position, while the type parameter is covariant.
                nestedCycleOK1 = nestedCycleOK or variance != 0 and varianceDiff
                self(arg, nestedCycleOK, nestedCycleOK1)

    def checkValidOperator(sym: Symbol)(using Context): Unit =
        """ Under -Yrequire-targetName, if `sym` has an operator name, check that it has a
            @targetName annotation.
        """
        if ctx.settings.YrequireTargetName.value:
            match sym.name.toTermName:
            case (name: SimpleName) if name.isOperatorName and not name.isSetterName and not name.isConstructorName and not sym.getAnnotation(defn.TargetNameAnnot).isDefined and not sym.`is`(Synthetic):
                report.warning(
                    i"{sym} has an operator name; it should come with an @targetName annotation",
                    sym.srcPos
                )
            case _: ()

    def checkNonCyclic(sym: Symbol, info: Type, reportErrors: Boolean)(using Context): Type =
        """ Check that `info` of symbol `sym` is not cyclic.
            @pre     sym is not yet initialized (i.e. its type is a Completer).
            @return  `info` where every legal F-bounded reference is protected
                            by a `LazyRef`, or `ErrorType` if a cycle was detected and reported.
        """
        checker = withMode(Mode.CheckCyclic)(new CheckNonCyclicMap(sym, reportErrors))
        try:
            toCheck =
                match info:
                case (info: RealTypeBounds) if sym.isOpaqueAlias: TypeAlias(sym.opaqueAlias)
                case _: info

            checker.checkInfo(toCheck)
        except CyclicReference as ex:
            if (reportErrors):
                errorType(IllegalCyclicTypeReference(ex, sym, checker.where, checker.lastChecked), sym.srcPos)
            else: info

    def checkRefinementNonCyclic(refinement: Tree, refineCls: ClassSymbol, seen: mutable.Set[Symbol])(using Context): Unit =
        """ Check that refinement satisfies the following two conditions
            1. No part of it refers to a symbol that's defined in the same refinement
               at a textually later point.
            2. All references to the refinement itself via `this` are followed by
               selections.
            Note: It's not yet clear what exactly we want to allow and what we want to rule out.
            This depends also on firming up the DOT calculus. For the moment we only issue
            deprecated warnings, not errors.
        """
        def flag(what: String, tree: Tree) =
            report.warning(i"{what} reference in refinement is deprecated", tree.srcPos)

        def forwardRef(tree: Tree) = flag("forward", tree)
        def selfRef(tree: Tree) = flag("self", tree)

        checkTree =
            new TreeAccumulator[Unit]:
                def checkRef(tree: Tree, sym: Symbol) =
                    if (sym.maybeOwner == refineCls and not seen(sym)): forwardRef(tree)

                def apply(x: Unit, tree: Tree)(using Context) =
                    match tree:
                    case (tree: MemberDef):
                        foldOver(x, tree)
                        seen += tree.symbol
                    case Select(This(_), _) as tree: checkRef(tree, tree.symbol)
                    case (tree: RefTree):
                        checkRef(tree, tree.symbol)
                        foldOver(x, tree)
                    case (tree: This) if tree.tpe.classSymbol == refineCls: selfRef(tree)
                    case (tree: TypeTree):
                        checkType =
                            new TypeAccumulator[Unit]:
                                def apply(x: Unit, tp: Type): Unit =
                                    match tp:
                                    case (tp: NamedType):
                                        checkRef(tree, tp.symbol)
                                        match tp.prefix:
                                        case (pre: ThisType): ()
                                        case pre: foldOver(x, pre)
                                    case (tp: ThisType) if tp.cls == refineCls: selfRef(tree)
                                    case _: foldOver(x, tp)

                        checkType((), tree.tpe)
                    case _: foldOver(x, tree)

        checkTree((), refinement)

    def checkNonCyclicInherited(joint: Type, parents: List[Type], decls: Scope, pos: SrcPos)(using Context): Unit =
        """ Check type members inherited from different `parents` of `joint` type for cycles,
            unless a type with the same name already appears in `decls`.
        """
        # If we don't have more than one parent, then there's nothing to check
        if (parents.lengthCompare(1) <= 0): return
        def qualifies(sym: Symbol) = sym.name.isTypeName and not sym.`is`(Private)
        withMode(Mode.CheckCyclic):
            abstractTypeNames =
                [mbr.name.asTypeName for parent in parents for mbr in parent.abstractTypeMembers if qualifies(mbr.symbol)]

            for name in abstractTypeNames:
                try:
                    mbr = joint.member(name)
                    match mbr.info:
                    case (bounds: TypeBounds): checkNonCyclic(mbr.symbol, bounds, reportErrors = True).isError
                    case _: ()
                except CyclicReference: report.error(em"cyclic reference involving type {name}", pos)

    def checkScala2Implicit(sym: Symbol)(using Context): Unit =
        def migration(msg: => Message) =
            report.errorOrMigrationWarning(msg, sym.srcPos, MigrationVersion.Scala2Implicits)

        def info =
            match sym:
            case (sym: ClassSymbol): sym.primaryConstructor.info
            case _: sym.info

        def paramName =
            match info.firstParamNames:
            case pname :: _: pname.show
            case _: "x"

        def paramTypeStr =
            match info.firstParamTypes:
            case pinfo :: _: pinfo.show
            case _: "T"

        def toFunctionStr(info: Type): String =
            match info:
            case ExprType(resType): i"() => {resType}"
            case (info: MethodType):
                i"({ctx.printer.paramsText(info).mkString()}) => {toFunctionStr(info.resType)}"
            case (info: PolyType):
                i"[{ctx.printer.paramsText(info).mkString()}] => {toFunctionStr(info.resType)}"
            case _: info.show

        if sym.isClass:
            migration:
                em"`implicit` classes are no longer supported. They can usually be replaced\n            |by extension methods. Example:\n            |\n            |    extension ({paramName}: {paramTypeStr})\n            |      // class methods go here, replace `this` by `{paramName}`\n            |\n            |Alternatively, convert to a regular class and define\n            |a given `Conversion` instance into that class. Example:\n            |\n            |    class {sym.name} ...\n            |    given Conversion[{paramTypeStr}, {sym.name}] = {sym.name}({paramName})\n            |\n            |"
        else if sym.isOldStyleImplicitConversion(directOnly = True):
            migration:
                em"`implicit` conversion methods are no longer supported. They can usually be\n            |replaced by given instances of class `Conversion`. Example:\n            |\n            |    given Conversion[{paramTypeStr}, {sym.info.finalResultType}] = {paramName} => ...\n            |\n            |"
        else if sym.`is`(Method):
            if not sym.isOldStyleImplicitConversion(forImplicitClassOnly = True):
                migration:
                    em"`implicit` defs are no longer supported, use a `given` clause instead. Example:\n              |\n              |   given {sym.name}: {toFunctionStr(sym.info)} = ...\n              |\n              |"
        else if sym.isTerm and not sym.isOneOf(TermParamOrAccessor):
            def note =
                if sym.`is`(Lazy): ""
                else:
                    i"\n              |\n              |Note: given clauses are evaluated lazily unless the right hand side is\n              |a simple reference.  If eager evaluation of the value's right hand side\n              |is important, you can define a regular val and a given instance like this:\n              |\n              |    val {sym.name} = ...\n              |    given {sym.info} = {sym.name}"

            migration:
                em"`implicit` vals are no longer supported, use a `given` clause instead. Example:\n            |\n            |   given {sym.name}: {sym.info} = ...{note}\n            |\n            |"
    end checkScala2Implicit

    def checkErasedOK(sym: Symbol)(using Context): Unit =
        if sym.`is`(Method, butNot = Macro | Accessor) or sym.isOneOf(Lazy) or sym.isType:
            report.error(IllegalErasedDef(sym), sym.srcPos)

    def checkWellFormed(sym: Symbol)(using Context): Unit =
        """ Check that symbol's definition is well-formed."""
        def fail(msg: Message) = report.error(msg, sym.srcPos)
        def warn(msg: Message) = report.warning(msg, sym.srcPos)

        def checkWithDeferred(flag: FlagSet) =
            if (sym.isOneOf(flag)): fail(AbstractMemberMayNotHaveModifier(sym, flag))

        def checkNoConflict(flag1: FlagSet, flag2: FlagSet, msg: Message) =
            if (sym.isAllOf(flag1 | flag2)): fail(msg)

        def checkCombination(flag1: FlagSet, flag2: FlagSet) =
            if sym.isAllOf(flag1 | flag2):
                fail:
                    em"illegal combination of modifiers: `{flag1.flagsString}` and `{flag2.flagsString}` for: {sym}"

        def checkApplicable(flag: Flag, ok: Boolean) =
            if sym.`is`(flag, butNot = Synthetic) and not ok:
                fail(ModifierNotAllowedForDefinition(flag))
                sym.resetFlag(flag)

        if (sym.`is`(Inline) and (sym.`is`(ParamAccessor) and sym.owner.isClass or sym.`is`(TermParam) and not sym.owner.isInlineMethod)):
            fail(ParamsNoInline(sym.owner))
        if sym.isInlineMethod and not sym.`is`(Deferred) and sym.allOverriddenSymbols.nonEmpty:
            checkInlineOverrideParameters(sym)
        if sym.`is`(Implicit):
            assert(
                not sym.owner.`is`(Package),
                s"top-level implicit {sym} should be wrapped by a package after typer"
            )
            if sym.isType and (not sym.isClass or sym.`is`(Trait)): fail(TypesAndTraitsCantBeImplicit())
            else: checkScala2Implicit(sym)
        if sym.`is`(Transparent):  # ok
            if sym.isType:
                if not sym.isExtensibleClass:
                    fail(em"`transparent` can only be used for extensible classes and traits")
            else if sym.isMutableVar and sym.owner.isClass and Feature.ccEnabled or sym.isInlineMethod: ()
            else:
                def ccAdd = if Feature.ccEnabled: i" and mutable fields" else: ""
                fail(em"`transparent` can only be used for inline methods{ccAdd}")
        if (not sym.isClass and sym.`is`(Abstract)): fail(OnlyClassesCanBeAbstract(sym))
        # note: this is not covered by the next test since terms can be abstract (which is a dual-mode flag)
        # but they can never be one of ClassOnlyFlags
        if not sym.isClass and sym.isOneOf(ClassOnlyFlags):
            illegal = sym.flags & ClassOnlyFlags
            fail(em"only classes can be {illegal.flagsString}")
        if sym.isClass and sym.`is`(Override): report.deprecationWarning(OverrideClass(), sym.srcPos)
        if (sym.`is`(AbsOverride) and not sym.owner.`is`(Trait)): fail(AbstractOverrideOnlyInTraits(sym))
        if sym.`is`(Trait):
            if sym.`is`(Final): fail(TraitsMayNotBeFinal(sym))
            else if sym.`is`(Open): warn(RedundantModifier(Open))
        if sym.isAllOf(Abstract | Open): warn(RedundantModifier(Open))
        if sym.`is`(Open) and sym.isLocal: warn(RedundantModifier(Open))
        # Skip ModuleVal since the annotation will also be on the ModuleClass
        if sym.hasAnnotation(defn.TailrecAnnot):
            if not sym.isOneOf(Method | ModuleVal): fail(TailrecNotApplicable(sym))
            else if sym.`is`(Inline): fail(em"Inline methods cannot be @tailrec")
        if sym.hasAnnotation(defn.TargetNameAnnot) and sym.isClass and sym.isTopLevelClass:
            fail(TargetNameOnTopLevelClass(sym))
        if sym.hasAnnotation(defn.PublicInBinaryAnnot):
            if sym.`is`(Enum): fail(em"@publicInBinary cannot be used on enum definitions")
            else if sym.isType and not sym.`is`(Module) and not (sym.`is`(Given) or sym.companionModule.`is`(Given)):
                fail(em"@publicInBinary cannot be used on {sym.showKind} definitions")
            else if not sym.owner.isClass and not (sym.`is`(Param) and sym.owner.isConstructor):
                fail(em"@publicInBinary cannot be used on local definitions")
            else if sym.`is`(ParamAccessor) and sym.`is`(Private):
                fail(em"@publicInBinary cannot be non `val` constructor parameters")
            else if sym.`is`(Private) and not sym.privateWithin.exists and not sym.isConstructor:
                fail:
                    em"@publicInBinary cannot be used on private definitions\n\nConsider using `private[{sym.owner.name}]` or `protected` instead"
        if (sym.hasAnnotation(defn.NativeAnnot)):
            if (not sym.`is`(Deferred)): fail(NativeMembersMayNotHaveImplementation(sym))
            else if (sym.owner.`is`(Trait)): fail(TraitMayNotDefineNativeMethod(sym))
        else if (sym.`is`(Deferred, butNot = Param) and not sym.isType and not sym.isSelfSym):
            if (not sym.owner.isClass or sym.owner.`is`(Module) or sym.owner.isAnonymousClass):
                fail(OnlyClassesCanHaveDeclaredButUndefinedMembers(sym))
            checkWithDeferred(Private)
            checkWithDeferred(Final)
        if (sym.isValueClass and sym.`is`(Trait) and not sym.isRefinementClass):
            fail(CannotExtendAnyVal(sym))
        if (sym.isConstructor and not sym.isPrimaryConstructor and sym.owner.`is`(Trait, butNot = JavaDefined)):
            addendum = if ctx.settings.Ydebug.value: s" {sym.owner.flagsString}" else: ""
            fail(em"Traits cannot have secondary constructors{addendum}")
        if (not Feature.inlineTraitsEnabledSomewhere and sym.isAllOf(Inline | Trait)):
            fail(em"Inline traits are experimental and must be enabled")
        checkApplicable(
            Inline,
            sym.isTerm and not sym.`is`(Module) and not sym.isMutableVarOrAccessor or sym.`is`(Trait)
        )
        checkApplicable(Lazy, not sym.isOneOf(Method | Mutable))
        if (sym.isType and not sym.isOneOf(Deferred | JavaDefined)):
            for cls in sym.allOverriddenSymbols.filter(_.isClass):
                fail(CannotHaveSameNameAs(sym, cls, CannotHaveSameNameAs.CannotBeOverridden))
                sym.setFlag(Private)  # break the overriding relationship by making sym Private
        if sym.isWrappedToplevelDef and not sym.isType and sym.flags.`is`(Infix, butNot = Extension):
            fail(ModifierNotAllowedForDefinition(Flags.Infix, s"A top-level {sym.showKind} cannot be infix."))
        if sym.isUpdateMethod and not sym.owner.derivesFrom(defn.Caps_Stateful):
            fail(em"Update method {sym.name} must be declared in a class extending the `Stateful` trait.")
        if sym.`is`(Erased): checkErasedOK(sym)
        checkCombination(Final, Open)
        checkCombination(Sealed, Open)
        checkCombination(Final, Sealed)
        checkCombination(Private, Protected)
        checkCombination(Abstract, Override)
        checkCombination(Private, Override)
        if sym.isType and not sym.isClass: checkCombination(Private, Opaque)
        checkCombination(Lazy, Inline)
        # The issue with `erased inline` is that the erased semantics get lost
        # as the code is inlined and the reference is removed before the erased usage check.
        checkCombination(Erased, Inline)
        checkNoConflict(Tracked, Mutable, em"mutable variables may not be `tracked`")
        checkNoConflict(Lazy, ParamAccessor, em"parameter may not be `lazy`")

    def checkWellFormedModule(mdef: untpd.ModuleDef)(using Context) =
        """ Check for illegal or redundant modifiers on modules. This is done separately
            from checkWellformed, since the original module modifiers don't surivive desugaring
        """
        mods = mdef.mods
        def flagSourcePos(flag: Flag) = untpd.flagSourcePos(mdef, flag)
        if mods.`is`(Open): report.error(ModifierNotAllowedForDefinition(Open), flagSourcePos(Open))
        if mods.`is`(Into): report.error(ModifierNotAllowedForDefinition(Into), flagSourcePos(Open))
        if mods.`is`(Abstract):
            report.error(ModifierNotAllowedForDefinition(Abstract), flagSourcePos(Abstract))
        if mods.`is`(Sealed): report.error(ModifierNotAllowedForDefinition(Sealed), flagSourcePos(Sealed))
        if mods.`is`(Final, butNot = Synthetic):
            report.warning(RedundantModifier(Final), flagSourcePos(Final))
        if mods.`is`(Infix): report.error(ModifierNotAllowedForDefinition(Infix), flagSourcePos(Infix))

    def checkNoPrivateLeaks(sym: Symbol)(using Context): Type =
        """ Check the type signature of the symbol `M` defined by `tree` does not refer
            to a private type or value which is invisible at a point where `M` is still
            visible.

            As an exception, we allow references to type aliases if the underlying
            type of the alias is not a leak, and if `sym` is not a type. The rationale
            for this is that the inferred type of a term symbol might contain leaky
            aliases which should be removed (see leak-inferred.scala for an example),
            but a type symbol definition will not contain leaky aliases unless the
            user wrote them, so we can ask the user to change his definition. The more
            practical reason for not transforming types is that `checkNoPrivateLeaks`
            can force a lot of denotations, and this restriction means that we never
            need to run `TypeAssigner#avoidPrivateLeaks` on type symbols when
            unpickling, which avoids some issues related to forcing order.

            See i997.scala for negative tests, and i1130.scala for a case where it
            matters that we transform leaky aliases away.

            @return The `info` of `sym`, with problematic aliases expanded away.
        """
        class NotPrivate extends TypeMap:
            var errors: List[Message] := Nil
            private var inCaptureSet: Boolean := False

            def accessBoundary(sym: Symbol): Symbol =
                if (sym.`is`(Private) or not sym.owner.isClass): sym.owner
                else if (sym.privateWithin.exists): sym.privateWithin
                else if (sym.`is`(Package)): sym
                else: accessBoundary(sym.owner)

            val symBoundary = accessBoundary(sym)

            def isLeaked(other: Symbol) =
                """ Is `other` leaked outside its access boundary ?
                    @pre  The signature of `sym` refers to `other`
                """
                other.`is`(Private, butNot = TypeParam) and:
                    otherBoundary = other.owner
                    otherLinkedBoundary = otherBoundary.linkedClass
                    not (symBoundary.isContainedIn(otherBoundary) or otherLinkedBoundary.exists and symBoundary.isContainedIn(otherLinkedBoundary))
                and not (inCaptureSet and (not Feature.ccEnabled or other.isAllOf(LocalParamAccessor)))

            # All references are skipped in capture sets when CC is not enabled.
            # Class parameters in capture sets are not treated as leaked since in
            # phase CheckCaptures these are treated as normal vals.

            def apply(tp: Type): Type =
                match tp:
                case (tp: NamedType):
                    prevErrors = errors

                    var tp1 :=
                        if (isLeaked(tp.symbol)):
                            errors :=
                                em"non-private {sym.showLocated} refers to private {tp.symbol}\nin its type signature {sym.info}" :: errors
                            tp
                        else: mapOver(tp)

                    if ((errors `ne` prevErrors) and tp.info.isTypeAlias):
                        # try to dealias to avoid a leak error
                        savedErrors = errors
                        errors := prevErrors
                        tp2 = apply(tp.superType)
                        if (errors `eq` prevErrors): tp1 := tp2 else: errors := savedErrors
                    tp1
                case (tp: ClassInfo):
                    def transformedParent(tp: Type): Type =
                        match tp:
                        case (ref: TypeRef): ref
                        case (ref: AppliedType): ref
                        case AnnotatedType(parent, annot): AnnotatedType(transformedParent(parent), annot)
                        case _: defn.ObjectType  # can happen if class files are missing

                    tp.derivedClassInfo(
                        prefix = apply(tp.prefix),
                        declaredParents = tp.declaredParents.map(p => transformedParent(apply(p)))
                    )
                case AnnotatedType(underlying, annot: RetainingAnnotation) as tp:
                    underlying1 = self(underlying)
                    saved = inCaptureSet
                    inCaptureSet := True
                    annot1 = annot.mapWith(self)
                    inCaptureSet := saved
                    derivedAnnotatedType(tp, underlying1, annot1)
                case _: mapOver(tp)

        notPrivate = new NotPrivate
        info = notPrivate(sym.info)
        notPrivate.errors.foreach(report.errorOrMigrationWarning(_, sym.srcPos, MigrationVersion.Scala2to3))
        info

    def checkDerivedValueClass(cdef: untpd.TypeDef, clazz: Symbol, stats: List[Tree])(using Context): Unit =
        """ Verify classes extending AnyVal meet the requirements"""
        def checkValueClassMember(stat: Tree) =
            match stat:
            case (_: TypeDef) if stat.symbol.isClass:
                report.error(ValueClassesMayNotDefineInner(clazz, stat.symbol), stat.srcPos)
            case (_: ValDef) if not stat.symbol.`is`(ParamAccessor):
                report.error(ValueClassesMayNotDefineNonParameterField(clazz, stat.symbol), stat.srcPos)
            case (_: DefDef) if stat.symbol.isConstructor:
                report.error(ValueClassesMayNotDefineASecondaryConstructor(clazz, stat.symbol), stat.srcPos)
            case (_: MemberDef) | (_: Import) | (_: Export) | EmptyTree: ()
            # ok
            case _: report.error(ValueClassesMayNotContainInitalization(clazz), stat.srcPos)

        inline def checkParentIsNotAnyValAlias(): Unit =
            match cdef.rhs:
            case (impl: Template):
                parent = impl.parents.head
                if parent.symbol.isAliasType and parent.typeOpt.dealias =:= defn.AnyValType:
                    report.error(ValueClassCannotExtendAliasOfAnyVal(clazz, parent.symbol), cdef.srcPos)
            case _: ()

        # We don't check synthesised enum anonymous classes that are generated from
        # enum extending a value class type (AnyVal or an alias of it)
        # The error message 'EnumMayNotBeValueClassesID' will take care of generating the error message (See #22236)
        if (clazz.isDerivedValueClass and not clazz.isEnumAnonymClass):
            if (clazz.`is`(Trait)): report.error(CannotExtendAnyVal(clazz), clazz.srcPos)
            if clazz.`is`(Module): report.error(CannotExtendAnyVal(clazz), clazz.srcPos)
            if (clazz.`is`(Enum)): report.error(EnumMayNotBeValueClasses(clazz), clazz.srcPos)
            if (clazz.`is`(Abstract)): report.error(ValueClassesMayNotBeAbstract(clazz), clazz.srcPos)
            if (not clazz.isStatic): report.error(ValueClassesMayNotBeContainted(clazz), clazz.srcPos)
            checkParentIsNotAnyValAlias()
            if (isDerivedValueClass(underlyingOfValueClass(clazz.asClass).classSymbol)):
                report.error(ValueClassesMayNotWrapAnotherValueClass(clazz), clazz.srcPos)
            else:
                clParamAccessors =
                    clazz.asClass.paramAccessors.filter(param => param.isTerm and not param.`is`(Flags.Accessor))

                match clParamAccessors:
                case param :: params:
                    if (defn.isContextFunctionType(param.info)):
                        report.error("value classes are not allowed for context function types", param.srcPos)
                    if (param.`is`(Mutable)): report.error(ValueClassParameterMayNotBeAVar(clazz, param), param.srcPos)
                    if (param.info.isInstanceOf[ExprType]):
                        report.error(ValueClassParameterMayNotBeCallByName(clazz, param), param.srcPos)
                    if (param.`is`(Erased)):
                        report.error("value class first parameter cannot be `erased`", param.srcPos)
                    else:
                        for p in params:
                            if not p.`is`(Erased):
                                report.error("value class can only have one non `erased` parameter", p.srcPos)
                case Nil: report.error(ValueClassNeedsOneValParam(clazz), clazz.srcPos)
            stats.foreach(checkValueClassMember)

    def checkInlineOverrideParameters(sym: Symbol)(using Context): Unit =
        """ Check the inline override methods only use inline parameters if they override an inline parameter."""
        lazy val params = sym.paramSymss.flatten
        for sym2 in sym.allOverriddenSymbols:
            for (p1, p2) in sym.paramSymss.flatten.lazyZip(sym2.paramSymss.flatten):
                if p1.`is`(Inline) != p2.`is`(Inline):
                    report.error(
                        if p2.`is`(Inline): "Cannot override inline parameter with a non-inline parameter" else: "Cannot override non-inline parameter with an inline parameter",
                        p1.srcPos
                    )

    def checkAndAdaptExperimentalImports(trees: List[Tree])(using Context): Unit =
        """ Check that experimental language imports in `trees`
            are done only in experimental scopes. For top-level
            experimental imports, all top-level definitions are transformed
            to @experimental definitions.
        """
        def nonExperimentalTopLevelDefs(): List[Symbol] =
            new TreeAccumulator[List[Symbol]]:
                override def apply(x: List[Symbol], tree: tpd.Tree)(using Context): List[Symbol] =
                    def addIfNotExperimental(sym: Symbol) = if not sym.isExperimental: sym :: x else: x
                    match tree:
                    case tpd.PackageDef(_, contents): apply(x, contents)
                    case tpd.TypeDef(_, temp: Template) as typeDef if typeDef.symbol.isPackageObject:
                        apply(x, temp.body)
                    case (mdef: tpd.MemberDef): addIfNotExperimental(mdef.symbol)
                    case _: x
            .apply(Nil, ctx.compilationUnit.tpdTree)

        def unitExperimentalLanguageImports =
            def isAllowedImport(sel: untpd.ImportSelector) =
                name = Feature.experimental(sel.name)
                name == Feature.scala2macros or Feature.nonViralExperimentalFeatures.contains(name)

            trees.filter:
                case Import(qual, selectors):
                    match languageImport(qual):
                    case Some(nme.experimental):
                        not selectors.forall(isAllowedImport) and not ctx.owner.isInExperimentalScope
                    case _: False
                case _: False

        if ctx.owner.`is`(Package) or ctx.owner.name.startsWith(str.REPL_SESSION_LINE):
            def markTopLevelDefsAsExperimental(why: String): Unit =
                for sym in nonExperimentalTopLevelDefs():
                    sym.addAnnotation(ExperimentalAnnotation(s"Added by {why}", sym.span))

            match unitExperimentalLanguageImports:
            case imp :: _: markTopLevelDefsAsExperimental(i"top level {imp}")
            case _:
                match Feature.experimentalEnabledByLanguageSetting:
                case Some(sel): markTopLevelDefsAsExperimental(i"-language:experimental.{sel}")
                case _ if ctx.settings.experimental.value: markTopLevelDefsAsExperimental(i"-experimental")
                case _: ()
        else:
            for imp in unitExperimentalLanguageImports:
                Feature.checkExperimentalFeature("feature local import", imp.srcPos)
    end checkAndAdaptExperimentalImports

    def checkPolyFunctionExtension(templ: Template)(using Context): Unit =
        """ Check that users do not extend the `PolyFunction` trait.
            We only allow compiler generated `PolyFunction`s.
        """
        match templ.parents.find(_.tpe.derivesFrom(defn.PolyFunctionClass)):
        case Some(parent):
            report.error(
                s"`PolyFunction` marker trait is reserved for compiler generated refinements",
                parent.srcPos
            )
        case `None`: ()

    def checkNamedArgumentForJavaAnnotation(annot: untpd.Tree, sym: ClassSymbol)(using Context): untpd.Tree =
        """ check that parameters of a java defined annotations are all named arguments if we have more than one parameter"""
        assert(sym.`is`(JavaDefined))
        def annotationHasValueField: Boolean = sym.info.decls.exists(_.name == nme.value)

        lazy val annotationFieldNamesByIdx: Map[Int, TermName] =
            sym.info.decls.filter(decl => decl.`is`(Method) and decl.name != nme.CONSTRUCTOR).map(_.name.toTermName).zipWithIndex.map(_.swap).toMap

        match annot:
        case untpd.Apply(fun, List(param)) if not param.isInstanceOf[untpd.NamedArg] and annotationHasValueField:
            untpd.cpy.Apply(annot)(fun, List(untpd.cpy.NamedArg(param)(nme.value, param)))
        case untpd.Apply(_, params):
            for (param, paramIdx) in params.zipWithIndex:
                if not param.isInstanceOf[untpd.NamedArg]:
                    report.errorOrMigrationWarning(
                        NonNamedArgumentInJavaAnnotation(),
                        param,
                        MigrationVersion.NonNamedArgumentInJavaAnnotation
                    )
                    if MigrationVersion.NonNamedArgumentInJavaAnnotation.needsPatch:
                        annotationFieldNamesByIdx.get(paramIdx).foreach: paramName =>
                            patch(param.span.startPos, s"{paramName} = ")
            annot
        case _: annot
    end checkNamedArgumentForJavaAnnotation

    trait ReChecking extends Checking:
        from .tpd import *
        override open def checkEnumParent(cls: Symbol, firstParent: Symbol)(using Context): Unit = ()

        override open def checkEnum(cdef: untpd.TypeDef, cls: Symbol, firstParent: Symbol)(using Context): Unit =
            ()

        override open def checkRefsLegal(tree: tpd.Tree, badOwner: Symbol, allowed: (Name, Symbol) => Boolean, where: String)(using Context): Unit =
            ()

        override open def checkFullyAppliedType(tree: Tree, prefix: String)(using Context): Unit = ()
        override open def checkEnumCaseRefsLegal(cdef: TypeDef, enumCtx: Context)(using Context): Unit = ()
        override open def checkAnnotApplicable(annot: Tree, sym: Symbol)(using Context): Boolean = True
        override open def checkMatchable(tp: Type, pos: SrcPos, pattern: Boolean)(using Context): Unit = ()
        override open def checkNoModuleClash(sym: Symbol)(using Context) = ()
        override open def checkCanThrow(tp: Type, span: Span)(using Context): Tree = EmptyTree
        override open def checkCatch(pat: Tree, guard: Tree)(using Context): Unit = ()
        override open def checkNoContextFunctionType(tree: Tree)(using Context): Unit = ()

        override open def checkFeature(name: TermName, description: => String, featureUseSite: Symbol, pos: SrcPos, severity: Severity)(using Context): Unit =
            ()

    trait NoChecking extends ReChecking:
        from .tpd import *

        override open def checkNonCyclic(sym: Symbol, info: TypeBounds, reportErrors: Boolean)(using Context): Type =
            info

        override open def checkNonCyclicInherited(joint: Type, parents: List[Type], decls: Scope, pos: SrcPos)(using Context): Unit =
            ()

        override open def checkStable(tp: Type, pos: SrcPos, kind: String)(using Context): Unit = ()

        override open def checkClassType(tp: Type, pos: SrcPos, traitReq: Boolean, stablePrefixReq: Boolean, refinementOK: Boolean)(using Context): Type =
            tp

        override open def checkImplicitConversionDefOK(sym: Symbol)(using Context): Unit = ()

        override open def checkImplicitConversionUseOK(tree: Tree, expected: Type)(using Context): Boolean =
            True

        override open def checkFeasibleParent(tp: Type, pos: SrcPos, where: => String = "")(using Context): Type =
            tp

        override open def checkAnnotArgs(tree: Tree)(using Context): {tree} = tree
        override open def checkNoTargetNameConflict(stats: List[Tree])(using Context): Unit = ()
        override open def checkParentCall(call: Tree, caller: ClassSymbol)(using Context): Unit = ()
        override open def checkSimpleKinded(tpt: Tree)(using Context): Tree = tpt

        override open def checkDerivedValueClass(cdef: untpd.TypeDef, clazz: Symbol, stats: List[Tree])(using Context): Unit =
            ()

        override open def checkCaseInheritance(parentSym: Symbol, caseCls: ClassSymbol, pos: SrcPos)(using Context): Unit =
            ()

        override open def checkNoForwardDependencies(vparams: List[ValDef])(using Context): Unit = ()
        override open def checkMembersOK(tp: Type, pos: SrcPos)(using Context): Type = tp
        override open def checkInInlineContext(what: String, pos: SrcPos)(using Context): Unit = ()
        override open def checkValidInfix(tree: untpd.InfixOp, meth: Symbol)(using Context): Unit = ()

        override open def checkImportSelectors(qualType: Type, selectors: List[untpd.ImportSelector])(using Context): Unit =
            ()

trait Checking:
    from .tpd import *

    open def checkNonCyclic(sym: Symbol, info: TypeBounds, reportErrors: Boolean)(using Context): Type =
        Checking.checkNonCyclic(sym, info, reportErrors)

    open def checkNonCyclicInherited(joint: Type, parents: List[Type], decls: Scope, pos: SrcPos)(using Context): Unit =
        Checking.checkNonCyclicInherited(joint, parents, decls, pos)

    open def checkStable(tp: Type, pos: SrcPos, kind: String)(using Context): Unit =
        """ Check that type `tp` is stable."""
        def captureSetException =
            match tp:
            case (tp: TermRef) if ctx.mode.`is`(Mode.InCaptureSet):
                tp.symbol.exists and not tp.symbol.isDisallowedInCapset and not tp.symbol.isAllOf(InlineParam)
            case _: False

        if not tp.isStable and not tp.isErroneous and not captureSetException:
            report.error(NotAPath(tp, kind), pos)

    open def checkRealizableBounds(cls: Symbol, pos: SrcPos)(using Context): Unit =
        """ Check that all type members of `tp` have realizable bounds"""
        rstatus = boundsRealizability(cls.thisType)
        if (rstatus `ne` Realizable):
            report.error(em"{cls} cannot be instantiated since it{rstatus.msg}", pos)

    open def checkIrrefutable(sel: Tree, pat: Tree, isPatDef: Boolean)(using Context): Boolean =
        """ Check that pattern `pat` is irrefutable for scrutinee type `sel.tpe`.
            This means `sel` is either marked `: @RuntimeChecked`, `: @unchecked` (old style),
            or `sel.tpe` conforms to the pattern's type. If pattern is an Unapply,
            also check that the extractor is
            irrefutable, and do the check recursively.
        """
        pt = sel.tpe

        enum Reason:
            case NonConforming, RefutableExtractor

        def fail(pat: Tree, pt: Type, reason: Reason): Boolean =
            from .Reason import *

            message =
                match reason:
                case NonConforming:
                    var reportedPt := pt.dropAnnot(defn.UncheckedAnnot).dropAnnot(defn.RuntimeCheckedAnnot)
                    if not pat.tpe.isSingleton: reportedPt := reportedPt.widen
                    problem = if pat.tpe <:< reportedPt: "is more specialized than" else: "does not match"
                    em"pattern's type {pat.tpe} {problem} the right hand side expression's type {reportedPt}"
                case RefutableExtractor:
                    extractor =
                        match pat:
                        case UnApply(fn, _, _):
                            match tpd.funPart(fn):
                            case Select(id, _) if not id.isEmpty: id.show
                            case _: ""
                        case QuotePattern(_, body, _): if body.isTerm: "'{...}" else: "'[...]"

                    if extractor.isEmpty: em"pattern binding uses refutable extractor"
                    else: em"pattern binding uses refutable extractor `{extractor}`"

            fix =
                if isPatDef:
                    patchText = if sourceVersion.isAtLeast(`3.8`): ".runtimeChecked" else: ": @unchecked"
                    s"adding `{patchText}` after the expression"
                else: "adding the `case` keyword before the full pattern"

            addendum =
                if isPatDef: "may result in a MatchError at runtime"
                else: "will result in a filtering for expression (using `withFilter`)"

            usage =
                match reason:
                case NonConforming: "the narrowing"
                case RefutableExtractor: "this usage"

            pos =
                if isPatDef:
                    match reason:
                    case NonConforming: sel.srcPos
                    case RefutableExtractor: pat.source.atSpan(pat.span `union` sel.span)
                else: pat.srcPos

            def rewriteMsg =
                Message.rewriteNotice(
                    "This patch",
                    if isPatDef and sourceVersion.isAtLeast(`3.8`): `3.8-migration` else: `3.2-migration`
                )

            # we tighten for-comprehension without `case` to error in 3.4,
            # but we keep pat-defs as warnings for now (".runtimeChecked"),
            # until we propose an alternative way to assert exhaustivity to the typechecker.
            report.errorOrMigrationWarning(
                message.append(i"|\n              |\n              |If {usage} is intentional, this can be communicated by {fix},\n              |which {addendum}.{rewriteMsg}"),
                pos,
                if isPatDef: MigrationVersion.ForComprehensionUncheckedPathDefs else: MigrationVersion.ForComprehensionPatternWithoutCase
            )
            False

        # Is scrutinee type `pt` a subtype of `pat.tpe`, after stripping named tuples
        # and accounting for large generic tuples?
        # Named tuples need to be stripped off, since names are dropped in patterns
        def conforms(pat: Tree, pt: Type): Boolean =  # See isTupleXXLExtract, fixes TupleXXL parameter type
            pt.isTupleXXLExtract(pat.tpe) or pt.stripNamedTuple <:< pat.tpe
            or (pt.widen `ne` pt) and conforms(pat, pt.widen)

        def check(pat: Tree, pt: Type): Boolean = conforms(pat, pt) or fail(pat, pt, Reason.NonConforming)

        def recur(pat: Tree, pt: Type): Boolean =  # avoid spurious warning
            not sourceVersion.isAtLeast(`3.2`) or pt.hasAnnotation(defn.UncheckedAnnot) or pt.hasAnnotation(defn.RuntimeCheckedAnnot) or pat.tpe.isErroneous or pt.isErroneous or:
                patmatch.println(i"check irrefutable {pat}: {pat.tpe} against {pt}")
                match pat:
                case Bind(_, pat1): recur(pat1, pt)
                case UnApply(fn, implicits, pats):
                    check(pat, pt) and (isIrrefutable(fn, pats.length) or fail(pat, pt, Reason.RefutableExtractor)) and:
                        # Strip NamedArg wrappers since patterns have already been reordered
                        # by adaptPatternArgs during typing. This prevents checkWellFormedTupleElems
                        # from incorrectly flagging the mix of NamedArg and wildcard patterns.
                        normalizedPats =
                            pats.map:
                                case NamedArg(_, pat): pat
                                case pat: pat

                        argPts = UnapplyArgs(fn.tpe.widen.finalResultType, fn, normalizedPats, pat.srcPos).argTypes
                        pats.corresponds(argPts)(recur)
                case Alternative(pats): pats.forall(recur(_, pt))
                case Typed(arg, tpt): check(pat, pt) and recur(arg, pt)
                case NamedArg(name, pat): recur(pat, pt)
                case Ident(nme.WILDCARD): True
                case (pat: QuotePattern):
                    isIrrefutableQuotePattern(pat, pt) or fail(pat, pt, Reason.RefutableExtractor)
                case _: check(pat, pt)

        recur(pat, pt)

    private def checkLegalImportOrExportPath(path: Tree, kind: String)(using Context): Unit =
        checkStable(path.tpe, path.srcPos, kind)
        if (not ctx.isAfterTyper): Checking.checkRealizable(path.tpe, path.srcPos)
        if not isIdempotentExpr(path) and not path.tpe.isErroneous:
            report.error(em"import prefix is not a pure expression", path.srcPos)

    open def checkLegalImportPath(path: Tree)(using Context): Unit =
        """ Check that `path` is a legal prefix for an import clause"""
        checkLegalImportOrExportPath(path, "import prefix")
        match languageImport(path):
        case Some(prefix):
            required =
                if prefix == nme.experimental: defn.LanguageExperimentalModule
                else if prefix == nme.deprecated: defn.LanguageDeprecatedModule
                else: defn.LanguageModule

            # `magic.language` is an alias of `scala.language`
            if path.symbol != required and not (path.tpe `frozen_<:<` required.termRef):
                report.error(
                    em"import looks like a language import, but refers to something else: {path.symbol.showLocated}",
                    path.srcPos
                )
        case `None`:
            foundClasses = path.tpe.classSymbols
            if foundClasses.contains(defn.LanguageModule.moduleClass) or foundClasses.contains(defn.LanguageExperimentalModule.moduleClass):
                report.error(em"no aliases can be used to refer to a language import", path.srcPos)

    open def checkLegalExportPath(path: Tree, selectors: List[untpd.ImportSelector])(using Context): Boolean =
        """ Check that `path` is a legal prefix for an export clause.
            @return whether the path itself is legal
        """
        isLegalPath = not ctx.reporter.reportsErrorsFor(checkLegalImportOrExportPath(path, "export prefix"))
        if selectors.exists(_.isWildcard) and path.tpe.classSymbol.`is`(PackageClass):
            # we restrict wildcard export from package as incremental compilation does not yet
            # register a dependency on "all members of a package" - see https://github.com/sbt/zinc/issues/226
            report.error(
                em"Implementation restriction: {path.tpe.classSymbol} is not a valid prefix for a wildcard export, as it is a package",
                path.srcPos
            )
        isLegalPath

    open def checkNonRootName(name: Name, nameSpan: Span)(using Context): Unit =
        """ Check that the definition name isn't root."""
        if name == nme.ROOTPKG:
            report.error(em"Illegal use of root package name.", ctx.source.atSpan(nameSpan))

    open def checkNoModuleClash(sym: Symbol)(using Context): Unit =
        """ Check that module `sym` does not clash with a class of the same name
            that is concurrently compiled in another source file.
        """
        effectiveOwner = sym.effectiveOwner
        if effectiveOwner.`is`(Package) and effectiveOwner.info.member(sym.name.moduleClassName).symbol.isAbsent():
            conflicting = effectiveOwner.info.member(sym.name.toTypeName).symbol
            if conflicting.exists:
                report.error(AlreadyDefined(sym.name, effectiveOwner, conflicting), sym.srcPos)

    open def checkClassType(tp: Type, pos: SrcPos, traitReq: Boolean, stablePrefixReq: Boolean, refinementOK: Boolean = False)(using Context): Type =
        """  Check that `tp` is a class type.
             Also, if `traitReq` is true, check that `tp` is a trait.
             Also, if `stablePrefixReq` is true and phase is not after RefChecks,
             check that class prefix is stable.
            @return  `tp` itself if it is a class or trait ref, ObjectType if not.
        """
        match tp.underlyingClassRef(refinementOK):
        case (tref: TypeRef):
            if (traitReq and not tref.symbol.`is`(Trait)): report.error(TraitIsExpected(tref.symbol), pos)
            if (stablePrefixReq and ctx.phase <= refchecksPhase): checkStable(tref.prefix, pos, "class prefix")
            tp
        case _:
            report.error(NotClassType(tp), pos)
            defn.ObjectType

    open def checkImplicitConversionDefOK(sym: Symbol)(using Context): Unit =
        """ If `sym` is an old-style implicit conversion, check that implicit conversions are enabled.
            @pre  sym.is(GivenOrImplicit)
        """
        if sym.isOldStyleImplicitConversion(directOnly = True):
            checkFeature(
                nme.implicitConversions,
                i"Definition of implicit conversion {sym}",
                ctx.owner.topLevelClass,
                sym.srcPos
            )

    open def checkImplicitConversionUseOK(tree: Tree, expected: Type)(using Context): Boolean =
        " If `tree` is an application of a new-style implicit conversion (using the apply\n method of a `scala.Conversion` instance), check that the expected type is\n annotated with @\\$into or that implicit conversions are enabled.\n @return  whether to proceed with the conversion"
        sym = tree.symbol
        if sym.name == nme.apply and sym.owner.isConversionClass and not sym.info.isErroneous and not expected.isConversionTargetType:
            def conv =
                match methPart(tree):
                case Select(qual, _): qual.symbol.orElse(sym.owner)
                case _: sym.owner

            checkFeature(
                nme.implicitConversions,
                i"Implicit conversion to type {expected} is not to an `into[...]` type.\n           |Therefore, the use of the implicit conversion {conv.showLocated}",
                NoSymbol,
                tree.srcPos,
                severity =
                    if sourceVersion.errorOnConversion: Severity.Error
                    else if sourceVersion.warnOnConversion: Severity.WarningThenError
                    else: Severity.FeatureWarning
            )
        True

    private def infixOKSinceFollowedBy(tree: untpd.Tree): Boolean =
        match tree:
        case (_: untpd.Block) | (_: untpd.Match): True
        case _: False

    open def checkValidInfix(tree: untpd.InfixOp, meth: Symbol)(using Context): Unit =
        """ Check that `tree` is a valid infix operation. That is, if the
            operator is alphanumeric, it must be declared `infix`.
        """
        match tree.op:
        case Ident(name: Name) as id:
            def methCompiledBeforeDeprecation =
                match meth.tastyInfo:
                case Some(info): info.version.major == 28 and info.version.minor < 4  # compiled before 3.4
                case _: False  # compiled with the current compiler

            match name.toTermName:
            case (name: SimpleName) if not untpd.isBackquoted(id) and not name.isOperatorName and not meth.isDeclaredInfix and not meth.maybeOwner.`is`(Scala2x) and not methCompiledBeforeDeprecation and not infixOKSinceFollowedBy(tree.right):
                val (kind, alternative) =
                    if (ctx.mode.`is`(Mode.Type)): ("type", (n: Name) => s"prefix syntax {n}[...]")
                    else if (ctx.mode.`is`(Mode.Pattern)): ("extractor", (n: Name) => s"prefix syntax {n}(...)")
                    else: ("method", (n: Name) => s"method syntax .{n}(...)")
                def rewriteMsg = Message.rewriteNotice("The latter", version = `3.4-migration`)
                report.errorOrMigrationWarning(
                    em"Alphanumeric {kind} {name} is not declared {hlAsKeyword("infix")}; it should not be used as infix operator.\n                  |Instead, use {alternative(name)} or backticked identifier `{name}`.{rewriteMsg}",
                    tree.op.srcPos,
                    MigrationVersion.AlphanumericInfix
                )
                if MigrationVersion.AlphanumericInfix.needsPatch:
                    patch(Span(tree.op.span.start, tree.op.span.start), "`")
                    patch(Span(tree.op.span.end, tree.op.span.end), "`")
            case _: ()

    open def checkFeature(name: TermName, description: => String, featureUseSite: Symbol, pos: SrcPos, severity: Severity = Severity.FeatureWarning)(using Context): Unit =
        """ Issue a feature warning if feature is not enabled"""
        if not Feature.enabled(name):
            report.featureWarning(name.toString, description, featureUseSite, severity, pos)

    open def checkFeasibleParent(tp: Type, pos: SrcPos, where: => String = "")(using Context): Type =
        """ Check that `tp` is a class type and that any top-level type arguments in this type
            are feasible, i.e. that their lower bound conforms to their upper bound. If a type
            argument is infeasible, issue and error and continue with upper bound.
        """
        def checkGoodBounds(tp: Type) =
            match tp:
            case TypeBounds(lo, hi) as tp if not (lo <:< hi):
                report.error(em"no type exists between low bound {lo} and high bound {hi}{where}", pos)
                TypeBounds(hi, hi)
            case _: tp

        match tp:
        case AndType(tp1, tp2) as tp:
            report.error(em"conflicting type arguments{where}", pos)
            tp1
        case AppliedType(tycon, args) as tp: tp.derivedAppliedType(tycon, args.mapConserve(checkGoodBounds))
        case (tp: RefinedType): tp.derivedRefinedType(refinedInfo = checkGoodBounds(tp.refinedInfo))
        case _: tp

    open def excludeFromDoubleDeclCheck(sym: Symbol)(using Context): Boolean = False
    """ A hook to exclude selected symbols from double declaration check"""

    open def matchesSameStatic(decl: Symbol, other: Symbol)(using Context): Boolean =
        def staticNonStaticPair = decl.isScalaStatic != other.isScalaStatic
        decl.matches(other) and not staticNonStaticPair

    open def checkNoDoubleDeclaration(cls: Symbol)(using Context): Unit =
        """ Check that class does not declare same symbol twice"""
        seen = mutable.Map.empty[Name, List[Symbol]].withDefaultValue(Nil)
        typr.println(i"check no double declarations {cls}")

        def checkDecl(decl: Symbol): Unit =
            for other in seen(decl.name):
                if decl.name != nme.ERROR and not decl.isAbsent() and not other.isAbsent():
                    typr.println(i"conflict? {decl} {other}")

                    def javaFieldMethodPair =
                        decl.`is`(JavaDefined) and other.`is`(JavaDefined) and decl.`is`(Method) != other.`is`(Method)

                    if matchesSameStatic(decl, other) and not javaFieldMethodPair:
                        def doubleDefError(decl: Symbol, other: Symbol): Unit =
                            if (not decl.info.isErroneous and not other.info.isErroneous):
                                report.error(DoubleDefinition(decl, other, cls), decl.srcPos)

                        if decl.name.`is`(DefaultGetterName) and ctx.reporter.errorsReported: ()  # do nothing; we already have reported an error that overloaded variants cannot have default arguments
                        else if decl.`is`(Synthetic): doubleDefError(other, decl)
                        else: doubleDefError(decl, other)
                    if decl.hasDefaultParams and other.hasDefaultParams:
                        report.error(em"two or more overloaded variants of {decl} have default arguments", decl.srcPos)
                        decl.resetFlag(HasDefaultParams)
            if not excludeFromDoubleDeclCheck(decl): seen(decl.name) := decl :: seen(decl.name)

        cls.info.decls.foreach(checkDecl)
        match cls.info:
        case ClassInfo(_, _, _, _, selfSym: Symbol): checkDecl(selfSym)
        case _: ()
    end checkNoDoubleDeclaration

    open def checkParentCall(call: Tree, caller: ClassSymbol)(using Context): Unit =
        if (not ctx.isAfterTyper):
            called = call.tpe.classSymbol
            if (called.`is`(JavaAnnotation)):
                report.error(
                    em"{called.name} must appear without any argument to be a valid class parent because it is a Java annotation",
                    call.srcPos
                )
            if (caller.`is`(Trait)):
                report.error(em"{caller} may not call constructor of {called}", call.srcPos)
            else if (called.`is`(Trait) and not caller.mixins.contains(called)):
                report.error(
                    em"{called} is already implemented by super{caller.superClass},\n                   |its constructor cannot be called again",
                    call.srcPos
                )

            # Check that constructor call is of the form _.<init>(args1)...(argsN).
            # This guards against calls resulting from inserted implicits or applies.
            def checkLegalConstructorCall(tree: Tree, encl: Tree, kind: String): Unit =
                match tree:
                case Apply(fn, _): checkLegalConstructorCall(fn, tree, "")
                case TypeApply(fn, _): checkLegalConstructorCall(fn, tree, "type ")
                case Select(_, nme.CONSTRUCTOR): ()  # ok
                case _: report.error(em"too many {kind}arguments in parent constructor", encl.srcPos)

            match call:
            case Apply(fn, _): checkLegalConstructorCall(fn, call, "")
            case _: ()

    open def checkSimpleKinded(tpt: Tree)(using Context): Tree =
        """ Check that `tpt` does not define a higher-kinded type"""
        if (not tpt.tpe.hasSimpleKind and not ctx.isJava):
            # be more lenient with missing type params in Java,
            # needed to make pos/java-interop/t1196 work.
            errorTree(tpt, MissingTypeParameterFor(tpt.tpe))
        else: tpt

    open def checkDerivedValueClass(cdef: untpd.TypeDef, clazz: Symbol, stats: List[Tree])(using Context): Unit =
        """ Verify classes extending AnyVal meet the requirements"""
        Checking.checkDerivedValueClass(cdef, clazz, stats)

    open def checkCaseInheritance(parent: Symbol, caseCls: ClassSymbol, pos: SrcPos)(using Context): Unit =
        """ Check that case classes are not inherited by case classes."""
        match parent:
        case (parent: ClassSymbol):
            if (parent.`is`(Case)):
                report.error(
                    em"case {caseCls} has case ancestor {parent}, but case-to-case inheritance is prohibited.\n                        |To overcome this limitation, use extractors to pattern match on non-leaf nodes.",
                    pos
                )
            else: checkCaseInheritance(parent.superClass, caseCls, pos)
        case _: ()

    open def checkNoForwardDependencies(vparams: List[ValDef])(using Context): Unit =
        """ Check that method parameter types do not reference their own parameter
            or later parameters in the same parameter section.
        """
        match vparams:
        case vparam :: vparams1:
            vparam.tpt.foreachSubTree:
                case (id: Ident) if vparams.exists(_.symbol == id.symbol):
                    report.error(em"illegal forward reference to method parameter", id.srcPos)
                case _: ()
            checkNoForwardDependencies(vparams1)
        case Nil: ()

    open def checkMembersOK(tp: Type, pos: SrcPos)(using Context): Type =
        """ Check that all named types that form part of this type have a denotation.
            Called on inferred (result) types of ValDefs and DefDefs.
            This could fail for types where the member was originally available as part
            of the self type, yet is no longer visible once the `this` has been replaced
            by some other prefix. See neg/i3083.scala
        """
        var ok := True

        val check: Type => Unit =
            case (ref: NamedType):
                d =
                    try: ref.denot
                    except TypeError as ex: NoDenotation

                if (not d.exists):
                    report.error(em"{ref} is not defined in inferred type {tp}", pos)
                    ok := False
            case _: ()

        tp.foreachPart(check, StopAt.Static)
        if (ok): tp else: UnspecifiedErrorType

    open def checkRefsLegal(tree: tpd.Tree, badOwner: Symbol, allowed: (Name, Symbol) => Boolean, where: String)(using Context): Unit =
        """ Check that all non-synthetic references of the form `<ident>` or
            `this.<ident>` in `tree` that refer to a member of `badOwner` are
            `allowed`. Also check that there are no other explicit `this` references
            to `badOwner`.
        """
        checker =
            new TreeTraverser:
                def traverse(t: Tree)(using Context) =
                    def check(owner: Symbol, checkedSym: Symbol) =
                        if (t.span.isSourceDerived and owner == badOwner):
                            match t:
                            case (t: RefTree) if allowed(t.name, checkedSym): ()
                            case _: report.error(em"illegal reference to {checkedSym} from {where}", t.srcPos)

                    sym = t.symbol
                    match t:
                    case Ident(_) | Select(This(_), _): check(sym.maybeOwner, sym)
                    case This(_): check(sym, sym)
                    case _: traverseChildren(t)

        checker.traverse(tree)

    open def checkFullyAppliedType(tree: Tree, prefix: String)(using Context): Unit =
        """ Check that user-defined (result) type is fully applied"""
        match tree:
        case TypeBoundsTree(lo, hi, alias):
            checkFullyAppliedType(lo, prefix)
            checkFullyAppliedType(hi, prefix)
            checkFullyAppliedType(alias, prefix)
        case Annotated(arg, annot): checkFullyAppliedType(arg, prefix)
        case LambdaTypeTree(_, body): checkFullyAppliedType(body, prefix)
        case (_: TypeTree): ()
        case _:
            if tree.tpe.typeParams.nonEmpty:
                what = if tree.symbol.exists: tree.symbol.show else: i"type {tree}"
                report.error(em"{prefix}{what} takes type parameters", tree.srcPos)

    open def checkInInlineContext(what: String, pos: SrcPos)(using Context): Unit =
        """ Check that we are in an inline context (inside an inline method or in inline code)"""
        if not Inlines.inInlineMethod and not ctx.isInlineContext:
            report.error(em"{what} can only be used in an inline method", pos)

    open def checkAnnotClass(tree: Tree)(using Context): Tree =
        """ Check that the class corresponding to this tree is either a Scala or Java annotation.

            @return The original tree or an error tree in case `tree` isn't a valid
                    annotation or already an error tree.
        """
        if tree.tpe.isError: return tree
        cls = Annotations.annotClass(tree)
        if cls.`is`(JavaDefined):
            if not cls.`is`(JavaAnnotation):
                errorTree(tree, em"{cls} is not a valid Java annotation: it was not declared with `@interface`")
            else: tree
        else if not cls.derivesFrom(defn.AnnotationClass):
            errorTree(
                tree,
                em"{cls} is not a valid Scala annotation: it does not extend `scala.annotation.Annotation`"
            )
        else if cls == defn.AssumeSafeAnnot and Feature.safeEnabled:
            errorTree(tree, em"@assumeSafe cannot be used in safe mode")
        else: tree

    open def checkAnnotArgs(tree: Tree)(using Context): {tree} =
        """ Check arguments of compiler-defined annotations"""
        cls = Annotations.annotClass(tree)
        match tree:
        case Apply(tycon, arg :: Nil) if cls == defn.TargetNameAnnot:
            match arg:
            case Literal(Constant("")): report.error(em"target name cannot be empty", arg.srcPos)
            case Literal(_): ()  # ok
            case _: report.error(em"@{cls.name} needs a string literal as argument", arg.srcPos)
        case Apply(tycon, arg :: Nil) if cls == defn.ImplicitNotFoundAnnot or cls == defn.ImplicitAmbiguousAnnot:
            match arg.tpe.widenTermRefExpr.normalized:
            case (_: ConstantType): ()
            case _: report.error(em"@{cls.name} requires constant expressions as a parameter", arg.srcPos)
        case _: ()
        tree

    open def checkEnum(cdef: untpd.TypeDef, cls: Symbol, firstParent: Symbol)(using Context): Unit =
        """ 1. Check that all case classes that extend `scala.reflect.Enum` are `enum` cases
            2. Check that parameterised `enum` cases do not extend java.lang.Enum.
            3. Check that only a static `enum` base class can extend java.lang.Enum.
            4. Check that user does not implement an `ordinal` method in the body of an enum class.
            5. Check that an enum extending java.lang.Enum has no type parameters and
               uses itself as the type argument to java.lang.Enum.
        """
        def existingDef(sym: Symbol, clazz: ClassSymbol)(using Context): Symbol =  # adapted from SyntheticMembers
            existing = sym.matchingMember(clazz.thisType)
            if existing != sym and not existing.`is`(Deferred): existing else: NoSymbol

        def checkExistingOrdinal(using Context) =
            decl = existingDef(defn.Enum_ordinal, cls.asClass)
            if decl.exists:
                if decl.owner == cls:
                    report.error(em"the ordinal method of enum {cls} can not be defined by the user", decl.srcPos)
                else:
                    report.error(
                        em"enum {cls} can not inherit the concrete ordinal method of {decl.owner}",
                        cdef.srcPos
                    )

        def checkJavaEnumTypeArg(using Context) =
            javaEnumBase = cls.thisType.baseType(defn.JavaEnumClass)
            if javaEnumBase.exists:
                match javaEnumBase.argInfos:
                case typeArg :: Nil:
                    if cls.typeParams.nonEmpty:
                        report.error(em"An enum extending java.lang.Enum cannot have type parameters", cdef.srcPos)
                    if typeArg.classSymbol `ne` cls:
                        report.error(
                            em"enum {cls} extends java.lang.Enum[{typeArg}], but the type argument must be the enum class itself",
                            cdef.srcPos
                        )
                case _: ()

        def isEnumAnonCls =
            cls.isAnonymousClass and cls.owner.isTerm
            and (cls.owner.flagsUNSAFE.isAllOf(EnumCase) or ((cls.owner.name `eq` nme.DOLLAR_NEW) and cls.owner.flagsUNSAFE.isAllOf(Private | Synthetic)))

        isJavaEnum = cls.derivesFrom(defn.JavaEnumClass)
        if isJavaEnum and cdef.mods.isEnumClass and not cls.isStatic:
            report.error(em"An enum extending java.lang.Enum must be declared in a static scope", cdef.srcPos)
        if isJavaEnum and cdef.mods.isEnumClass: checkJavaEnumTypeArg
        if not isEnumAnonCls:
            if cdef.mods.isEnumCase:
                if isJavaEnum:
                    report.error(
                        em"parameterized case is not allowed in an enum that extends java.lang.Enum",
                        cdef.srcPos
                    )
            else if cls.`is`(Case) or firstParent.`is`(Enum):
                # Since enums are classes and Namer checks that classes don't extend multiple classes, we only check the class
                # parent.
                #
                # this test allows inheriting from `Enum` by hand;
                # see enum-List-control.scala.
                report.error(ClassCannotExtendEnum(cls, firstParent), cdef.srcPos)
        if cls.isEnumClass and not isJavaEnum: checkExistingOrdinal

    open def checkEnumParent(cls: Symbol, firstParent: Symbol)(using Context): Unit =
        """ Check that the firstParent for an enum case derives from the declaring enum class, if not, adds it as a parent
            after emitting an error.

            This check will have no effect on simple enum cases as their parents are inferred by the compiler.
        """
        extension (sym: Symbol) def typeRefApplied(using Context): Type = sym.typeRef.appliedTo(sym.typeParams.map(_.info.loBound))

        def ensureParentDerivesFrom(enumCase: Symbol)(using Context) =
            enumCls = enumCase.owner.linkedClass
            if not firstParent.derivesFrom(enumCls):
                report.error(em"enum case does not extend its enum {enumCls}", enumCase.srcPos)
                match cls.info:
                case (info: ClassInfo):
                    cls.info := info.derivedClassInfo(declaredParents = enumCls.typeRefApplied :: info.declaredParents)
                case _: ()

        enumCase =
            if cls.flagsUNSAFE.isAllOf(EnumCase): cls
            else if cls.isAnonymousClass and cls.owner.flagsUNSAFE.isAllOf(EnumCase): cls.owner
            else: NoSymbol

        if enumCase.exists: ensureParentDerivesFrom(enumCase)
    end checkEnumParent

    open def checkEnumCaseRefsLegal(cdef: TypeDef, enumCtx: Context)(using Context): Unit =
        """ Check that all references coming from enum cases in an enum companion object
            are legal.
            @param  cdef     the enum companion object class
            @param  enumCtx  the context immediately enclosing the corresponding enum
        """
        def checkEnumCaseOrDefault(stat: Tree, caseCtx: Context) =
            def check(tree: Tree) =
                # allow access to `sym` if a typedIdent just outside the enclosing enum
                # would have produced the same symbol without errors
                def allowAccess(name: Name, sym: Symbol): Boolean =
                    testCtx = caseCtx.fresh.setNewTyperState()
                    ref = ctx.typer.typedIdent(untpd.Ident(name).withSpan(stat.span), WildcardType)(using testCtx)
                    ref.symbol == sym and not testCtx.reporter.hasErrors

                checkRefsLegal(tree, cdef.symbol, allowAccess, "enum case")

            if (stat.symbol.isAllOf(EnumCase)):
                match stat:
                case TypeDef(_, Template(DefDef(_, paramss, _, _), _, _, _) as impl):
                    paramss.foreach(_.foreach(check))
                    impl.parents.foreach(check)
                case (vdef: ValDef):
                    match vdef.rhs:
                    case Block((TypeDef(_, impl: Template) as clsDef) :: Nil, _) if clsDef.symbol.isAnonymousClass:
                        impl.parents.foreach(check)
                    case _: ()
                case _: ()
            else if (stat.symbol.`is`(Module) and stat.symbol.linkedClass.isAllOf(EnumCase)):
                match stat:
                case TypeDef(_, impl: Template):
                    for case (DefDef(DefaultGetterName(nme.CONSTRUCTOR, _), _, _, _) as defaultGetter) in impl.body:
                        check(defaultGetter.rhs)
                case _: ()

        match cdef.rhs:
        case (impl: Template):
            def isEnumCase(stat: Tree) =
                match stat:
                case (_: ValDef) | (_: TypeDef): stat.symbol.isAllOf(EnumCase)
                case _: False

            cases =
                [untpd.ImportSelector(untpd.Ident(stat.symbol.name.toTermName)) for stat in impl.body if isEnumCase(stat)]

            val caseImport: Import = Import(ref(cdef.symbol), cases)
            caseCtx = enumCtx.importContext(caseImport, caseImport.symbol)
            for stat in impl.body: checkEnumCaseOrDefault(stat, caseCtx)
        case _: ()

    open def checkAnnotApplicable(annot: Tree, sym: Symbol)(using Context): Boolean =
        """ check that annotation `annot` is applicable to symbol `sym`"""
        not:
            ctx.reporter.reportsErrorsFor:
                annotCls = Annotations.annotClass(annot)
                concreteAnnot = Annotations.ConcreteAnnotation(annot)
                pos = annot.srcPos
                if (annotCls == defn.MainAnnot):
                    if (not sym.isRealMethod): report.error(em"main annotation cannot be applied to {sym}", pos)
                    if (not sym.owner.`is`(Module) or not sym.owner.isStatic):
                        report.error(em"{sym} cannot be a main method since it cannot be accessed statically", pos)
                else if (annotCls == defn.ThrowsAnnot and not sym.`is`(Method) and not sym.isConstructor):
                    report.error(em"`@throws` only allowed for methods and constructors", pos)
                # TODO: Add more checks here

    open def checkNoTargetNameConflict(stats: List[Tree])(using Context): Unit =
        """ Check that symbol's external name does not clash with symbols defined in the same scope"""
        var seen := Set.empty[Name]
        for stat in stats:
            sym = stat.symbol
            tname = sym.targetName
            if tname != sym.name:
                preExisting = ctx.effectiveScope.lookup(tname)
                if preExisting.exists or seen.contains(tname):
                    report.error(
                        em"@targetName annotation {c'"'}{tname}{c'"'} clashes with other definition in same scope",
                        stat.srcPos
                    )
                if stat.isDef: seen += tname

    open def checkMatchable(tp: Type, pos: SrcPos, pattern: Boolean)(using Context): Unit =
        if not tp.derivesFrom(defn.MatchableClass) and sourceVersion.isAtLeast(`future-migration`):
            report.warning(MatchableWarning(tp, pattern), pos)

    open def checkCanThrow(tp: Type, span: Span)(using Context): Tree =
        """ Check that there is an implicit capability to throw a checked exception
            if the saferExceptions feature is turned on. Return that capability is it exists,
            EmptyTree otherwise.
        """
        if Feature.enabled(Feature.saferExceptions) and tp.isCheckedException:
            ctx.typer.implicitArgTree(defn.CanThrowClass.typeRef.appliedTo(tp), span)
        else: EmptyTree

    open def checkCatch(pat: Tree, guard: Tree)(using Context): Unit =
        """ Check that catch can generate a good CanThrow exception"""
        match pat:
        case Typed(_: Ident, tpt) if isFullyDefined(tpt.tpe, ForceDegree.none) and guard.isEmpty: ()
        # OK
        case Bind(_, pat1): checkCatch(pat1, guard)
        case _:
            req =
                if guard.isEmpty: "for cases of the form `ex: T` where `T` is fully defined"
                else: "if no pattern guard is given"

            report.error(
                em"Implementation restriction: cannot generate CanThrow capability for this kind of catch.\n            |CanThrow capabilities can only be generated {req}.",
                pat.srcPos
            )

    open def checkNoContextFunctionType(tree: Tree)(using Context): Unit =
        """ Check that tree does not define a context function type"""
        def recur(tp: Type): Unit =
            match tp.dealias:
            case (tp: HKTypeLambda): recur(tp.resType)
            case tp if defn.isContextFunctionType(tp):
                report.error(em"context function type cannot have opaque aliases", tree.srcPos)
            case _: ()

        recur(tree.tpe)

    open def checkImportSelectors(qualType: Type, selectors: List[untpd.ImportSelector])(using Context): Unit =
        """ (1) Check that every named import selector refers to a type or value member of the
            qualifier type.
            (2) Check that no import selector is renamed more than once.
        """
        originals = mutable.Set.empty[Name]
        targets = mutable.Set.empty[Name]

        def checkIdent(sel: untpd.ImportSelector): Unit =
            if sel.name != nme.ERROR and not qualType.member(sel.name).exists and not qualType.member(sel.name.toTypeName).exists:
                report.error(NotAMember(qualType, sel.name, "value", WildcardType), sel.imported.srcPos)
            if sel.isUnimport:
                if originals.contains(sel.name):
                    report.error(UnimportedAndImported(sel.name, targets.contains(sel.name)), sel.imported.srcPos)
            else:
                if targets.contains(sel.rename):
                    report.error(ImportedTwice(sel.rename), sel.renamed.orElse(sel.imported).srcPos)
                targets += sel.rename
            originals += sel.name

        if not ctx.compilationUnit.isJava: for sel in selectors: if not sel.isWildcard: checkIdent(sel)
    end checkImportSelectors
