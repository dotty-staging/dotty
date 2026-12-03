# package dotty.tools
# package dotc
# package typer
from .transform import *
from .core import *
from .core.TypeErrors import MissingType, TypeError
from .Symbols import *
from .Types import *
from .Contexts import *
from .Flags import *
from .Names import *
from .NameOps import *
from .NameKinds import *
from .StdNames import *
from .Denotations import *
from .Phases import *
from .SymDenotations import *
from .NameKinds import DefaultGetterName
from .util.Spans import *
from scala.collection import mutable, immutable
from .ast import *
from .ast.Desugar import desugar
from .MegaPhase import *
from .inlines import Inlines
from .config.Printers import checks, noPrinter, capt
from .Decorators import *
from .NullOpsDecorator import *
from .OverridingPairs import isOverridingPair
from .typer.ErrorReporting import *
from .config import Feature
from .config.Feature import warnOnMigration, migrateTo3, sourceVersion
from .config.SourceVersion import `3.0`
from .config import MigrationVersion
from .config.Printers import refcheck
from .reporting import *
from .reporting.messages import CannotExtendContextFunction, CannotExtendJavaEnum, ClassAndCompanionNameClash, ConcreteClassHasUnimplementedMethods, DoesNotConformToSelfType, DoubleDefinition, ExtensionHasDefault, ExtensionNullifiedByMember, IllegalParameterInit, InvalidReferenceInImplicitNotFoundAnnotation, JavaEnumParentArgs, OverrideError, OverridesNothing, OverridesNothingButNameExists, SynchronizedCallOnValueClass, TraitParameterUsedAsParentPrefix, UnboundPlaceholderParameter, UnqualifiedCallToAnyRefMethod, VolatileOnVal
from .Annotations import Annotation
from .Constants import Constant
from .cc import CCState
from .cc.CaptureOps import stripCapturing
from .cc.Mutability import isUpdateMethod
from .dotty.tools.dotc.util.Chars import isLineBreakChar, isWhitespace

object RefChecks:
    from .tpd import *
    val name: String = "refchecks"
    val description: String = "checks related to abstract members and overriding"

    private val defaultMethodFilter =
        new NameFilter:
            def apply(pre: Type, name: Name)(using Context): Boolean = name.`is`(DefaultGetterName)
            def isStable = True

    private def checkOverloadedRestrictions(clazz: Symbol)(using Context): Unit =
        """ Only one overloaded alternative is allowed to define default arguments"""
        # Using the default getters (such as methodName$default$1) as a cheap way of
        # finding methods with default parameters. This way, we can limit the members to
        # those with the DEFAULTPARAM flag, and infer the methods. Looking for the methods
        # directly requires inspecting the parameter list of every one. That modification
        # shaved 95% off the time spent in this method.

        for defaultGetterClass in List(clazz, clazz.companionModule.moduleClass):
            if defaultGetterClass.isClass:
                defaultGetterNames = defaultGetterClass.asClass.memberNames(defaultMethodFilter)

                defaultMethodNames =
                    defaultGetterNames `map` local:
                        _ =>
                            _.replace:
                                case DefaultGetterName(methName, _): methName

                for name in defaultMethodNames:
                    methods = clazz.thisType.member(name).alternatives.map(_.symbol)
                    haveDefaults = methods.filter(_.hasDefaultParams)
                    if (haveDefaults.length > 1):
                        owners = haveDefaults `map` (_.owner)
                        # constructors of different classes are allowed to have defaults
                        if (haveDefaults.exists(x => not x.isConstructor) or owners.distinct.size < haveDefaults.size):
                            report.error(
                                em"in {clazz}, multiple overloaded alternatives of {haveDefaults.head} define default arguments{if owners.forall(_ == clazz): "." else: i".\nThe members with defaults are defined in {owners.map(_.showLocated).mkString("", " and ", ".")}"}",
                                clazz.srcPos
                            )
        # Check for doomed attempt to overload applyDynamic
        if clazz.derivesFrom(defn.DynamicClass):
            for case (_, m1 :: m2 :: _) in clazz.info.member(nme.applyDynamic).alternatives.groupBy(_.symbol.typeParams.length):
                report.error(
                    "implementation restriction: applyDynamic cannot be overloaded except by methods with different numbers of type parameters, e.g. applyDynamic[T1](method: String)(arg: T1) and applyDynamic[T1, T2](method: String)(arg1: T1, arg2: T2)",
                    m1.symbol.srcPos
                )

    private def upwardsThisType(cls: Symbol)(using Context) =
        """ The this-type of `cls` which should be used when looking at the types of
            inherited members. If `cls` has a non-trivial self type, this returns a skolem
            with the class type instead of the `this-type` of the class as usual.
            This is done because otherwise we want to understand inherited infos
            as they are written, whereas with the this-type they could be
            more special. A test where this makes a difference is pos/i1401.scala.
            This one used to succeed only if forwarding parameters is on.
            (Forwarding tends to hide problems by binding parameter names).
        """
        match cls.info:
        case ClassInfo(_, _, _, _, tp: Type) if (tp.stripCapturing `ne` cls.typeRef) and not cls.isOneOf(FinalOrModuleClass):
            SkolemType(cls.appliedRef).withName(nme.this_)
        case _: cls.thisType

    def checkSelfAgainstParents(cls: ClassSymbol, parents: List[Symbol])(using Context): Unit =
        """  - Check that self type of `cls` conforms to self types of all `parents` as seen from
               `cls.thisType`
             - If self type of `cls` is explicit, check that it conforms to the self types
               of all its class symbols.
        """
        withMode(Mode.CheckBoundsOrSelfType):
            cinfo = cls.classInfo

            def checkSelfConforms(other: ClassSymbol) =
                var otherSelf := other.declaredSelfTypeAsSeenFrom(cls.thisType)
                if otherSelf.exists:
                    if not CCState.withGlobalCapAsRoot(#[ OK? We need this here since self types use `caps.any` instead of a LocalCap ]# cinfo.selfType <:< otherSelf):
                        report.error(
                            DoesNotConformToSelfType("illegal inheritance", cinfo.selfType, cls, otherSelf, "parent", other),
                            cls.srcPos
                        )

            for psym in parents: checkSelfConforms(psym.asClass)
    end checkSelfAgainstParents

    def checkParents(cls: Symbol, parentTrees: List[Tree])(using Context): Unit =
        """ Check that self type of this class conforms to self types of parents
            and required classes. Also check that only `enum` constructs extend
            `java.lang.Enum` and no user-written class extends ContextFunctionN.
        """
        match cls.info:
        case (cinfo: ClassInfo):
            psyms = cls.asClass.parentSyms
            checkSelfAgainstParents(cls.asClass, psyms)
            def isClassExtendingJavaEnum = not cls.isOneOf(Enum | Trait) and psyms.contains(defn.JavaEnumClass)
            # Prevent wrong `extends` of java.lang.Enum
            if isClassExtendingJavaEnum:
                if not migrateTo3: #[ always error, only traits or enum-syntax is possible under scala 3.x ]# report.error(CannotExtendJavaEnum(cls), cls.sourcePos)
                else:
                    # conditionally error, we allow classes to extend java.lang.Enum in scala 2 migration mode,
                    # however the no-arg constructor is forbidden, we must look at the parent trees to see
                    # which overload is called.
                    javaEnumCtor = defn.JavaEnumClass.primaryConstructor
                    parentTrees.exists:
                        case tpd.Apply(tpd.TypeApply(fn, _), _) as parent if fn.tpe.termSymbol `eq` javaEnumCtor:
                            # here we are simulating the error for missing arguments to a constructor.
                            report.error(JavaEnumParentArgs(parent.tpe), cls.sourcePos)
                            True
                        case _: False
            if psyms.exists(defn.isContextFunctionClass):
                report.error(CannotExtendContextFunction(cls), cls.sourcePos)

            def checkParamInits(app: Apply): Unit =
                """ Check that arguments passed to trait parameters conform to the parameter types
                    in the current class. This is necessary since parameter types might be narrowed
                    through intersection with other parent traits. See neg/i11018.scala.
                """
                parentCls = app.tpe.classSymbol
                if parentCls.`is`(Trait):
                    params = parentCls.asClass.paramGetters
                    args = termArgss(app).flatten
                    for (param, arg) in params.lazyZip(args):  # its type can be narrowed through intersection -> a check is needed
                        if not param.`is`(Private):
                            paramType = cls.thisType.memberInfo(param)
                            if not (arg.tpe <:< paramType):
                                argTypes = args.tpes
                                # it could still be OK but we might need to substitute arguments for parameters
                                # to account for dependent parameters. See pos/i11993.scala
                                if not (arg.tpe.subst(params, argTypes) <:< paramType.subst(params, argTypes)):
                                    report.error(IllegalParameterInit(arg.tpe, paramType, param, cls), arg.srcPos)

            for case (app: Apply) in parentTrees: checkParamInits(app)
        case _: ()

    private def checkParentPrefix(cls: Symbol, parent: Tree)(using Context): Unit =
        """ Disallow using trait parameters as prefix for its parents.

            The rationale is to ensure outer-related NPE never happen in Scala.
            Otherwise, outer NPE may happen, see tests/neg/i5083.scala
        """
        match parent.tpe.typeConstructor:
        case TypeRef(ref: TermRef, _):
            paramRefs = ref.namedPartsWith(ntp => ntp.symbol.enclosingClass == cls)
            if (paramRefs.nonEmpty): report.error(TraitParameterUsedAsParentPrefix(cls), parent.srcPos)
        case _: ()

    private def checkCompanionNameClashes(cls: Symbol)(using Context): Unit =
        """ Check that a class and its companion object to not both define
            a class or module with same name
        """
        if (not cls.owner.`is`(ModuleClass)):
            def clashes(sym: Symbol) =
                sym.isClass and sym.name.stripModuleClassSuffix == cls.name.stripModuleClassSuffix

            others = cls.owner.linkedClass.info.decls.filter(clashes)
            others.foreach(other => report.error(ClassAndCompanionNameClash(cls, other), cls.srcPos))

    # Override checking ------------------------------------------------------------

    open class OverridingPairsChecker(clazz: ClassSymbol, _self_ : Type)(using Context) extends OverridingPairs.Cursor(clazz):
        """ A class for checking all overriding pairs of `class` with a given check function"""
        override open def matches(sym1: Symbol, sym2: Symbol): Boolean =
            isOverridingPair(sym1, sym2, _self_)

        private def inLinearizationOrder(sym1: Symbol, sym2: Symbol, parent: Symbol): Boolean =
            owner1 = sym1.owner
            owner2 = sym2.owner

            def precedesIn(bcs: List[ClassSymbol]): Boolean =
                match (bcs: @unchecked):
                case bc :: bcs1:
                    if owner1 `eq` bc: True
                    else if owner2 `eq` bc: False
                    else: precedesIn(bcs1)
                case _: False

            precedesIn(parent.asClass.baseClasses)

        override open def canBeHandledByParent(sym1: Symbol, sym2: Symbol, parent: Symbol): Boolean =
            """ We can exclude pairs safely from checking only under three additional conditions
                 - their signatures also match in the parent class.
                   See neg/i12828.scala for an example where this matters.
                 - They overriding/overridden appear in linearization order.
                   See neg/i5094.scala for an example where this matters.
                 - They overriding/overridden appear in linearization order,
                   or the parent is a Java class (because linearization does not apply to java classes).
                   See neg/i5094.scala and pos/i18654.scala for examples where this matters.
                 - The overridden symbol is not `abstract override`. For such symbols
                   we need a more extensive test since the virtual super chain depends
                   on the precise linearization order, which might be different for the
                   subclass. See neg/i14415.scala.
            """
            isOverridingPair(sym1, sym2, parent.thisType).showing(i"already handled {sym1.showLocated}: {sym1.asSeenFrom(parent.thisType).signature}, {sym2.showLocated}: {sym2.asSeenFrom(parent.thisType).signature} = {result}", refcheck) and (inLinearizationOrder(sym1, sym2, parent) or parent.`is`(JavaDefined))
            and not sym2.`is`(AbsOverride)

        open def needsCheck(overriding: Symbol, overridden: Symbol)(using Context): Boolean = True
        """ A hook that allows to omit override checks between `overriding` and `overridden`.
            Overridden in capture checking to handle non-capture checked classes leniently.
        """

        open def adaptOverridePair(member: Symbol, memberTp: Type, otherTp: Type)(using Context): Option[(Type, Type)] =
            `None`
        """ Adapt member type and other type so that they can be compared with `frozen_<:<`.
            @return  optionally, if adaptation is necessary, the pair of adapted types (memberTp', otherTp')
            Note: we return an Option result to avoid a tuple allocation in the normal case
            where no adaptation is necessary.
        """

        #[protected]# open def additionalChecks(overriding: Symbol, overridden: Symbol)(using Context): Unit =
            ()

        open def checkAll(checkOverride: (Symbol, Symbol) => Unit) =
            while hasNext:
                if needsCheck(overriding, overridden):
                    checkOverride(overriding, overridden)
                    additionalChecks(overriding, overridden)
                next()
            # The OverridingPairs cursor does assume that concrete overrides abstract
            # We have to check separately for an abstract definition in a subclass that
            # overrides a concrete definition in a superclass. E.g. the following (inspired
            # from neg/i11130.scala) needs to be rejected as well:
            #
            #   class A { type T = B }
            #   class B extends A { override type T }
            for dcl in clazz.info.decls.iterator:
                if dcl.`is`(Deferred):
                    for other in dcl.allOverriddenSymbols: if not other.`is`(Deferred): checkOverride(dcl, other)
        end checkAll

        # Disabled for capture checking since traits can get different parameter refinements
        open def checkInheritedTraitParameters: Boolean = True
    end OverridingPairsChecker

    def implementationOf(clazz: ClassSymbol, mbr: Symbol)(using Context): PreDenotation =
        mbrDenot = mbr.asSeenFrom(clazz.thisType)
        def isConcrete(sym: Symbol) = sym.exists and not sym.isOneOf(NotConcrete)
        clazz.nonPrivateMembersNamed(mbr.name).filterWithPredicate: impl =>
            isConcrete(impl.symbol)
            and withMode(Mode.IgnoreCaptures)(mbrDenot.matchesLoosely(impl, alwaysCompareTypes = True))

    def hasJavaErasedOverriding(clazz: ClassSymbol, sym: Symbol)(using Context): Boolean =
        not erasurePhase.exists or #[ can't do the test, assume the best ]# atPhase(erasurePhase.next):
            clazz.info.nonPrivateMember(sym.name).hasAltWith: alt =>
                alt.symbol.`is`(JavaDefined, butNot = Deferred) and not sym.owner.derivesFrom(alt.symbol.owner)
                and alt.matches(sym)

    def ignoreDeferred(clazz: ClassSymbol, mbr: Symbol, checkJavaErasedOverriding: Boolean = True)(using Context): Boolean =  # not yet synthesized
        mbr.isType or mbr.isSuperAccessor or checkJavaErasedOverriding and mbr.`is`(JavaDefined) and hasJavaErasedOverriding(clazz, mbr)
        or mbr.`is`(Tracked)

    # Tracked members correspond to existing val parameters, so they don't
    # count as deferred. The val parameter could not implement the tracked
    # refinement since it usually has a wider type.

    def checkAllOverrides(clazz: ClassSymbol, makeOverridingPairsChecker: ((ClassSymbol, Type) => Context ?=> OverridingPairsChecker) | Null = None)(using Context): Unit =
        """ 1. Check all members of class `clazz` for overriding conditions.
            That is for overriding member M and overridden member O:

              1.1. M must have the same or stronger access privileges as O.
              1.2. O must not be effectively final.
              1.3. If M or O are extension methods, they must both be extension methods.
                   (Should be before the check for the need of `override` modifier.)
              1.4. O is deferred, or M has `override` modifier.
              1.5. If O is stable, then so is M.
              1.6. If O is a type alias, then M is an alias of O.
              1.7. If O is an abstract type then
                 1.7.1 either M is an abstract type, and M's bounds are sharper than O's bounds.
                       or M is a type alias or class which conforms to O's bounds.
                 1.7.2 higher-order type arguments must respect bounds on higher-order type parameters  -- @M
                        (explicit bounds and those implied by variance annotations) -- @see checkKindBounds
              1.8. If O and M are values, then
              1.8.1  M's type is a subtype of O's type, or
              1.8.2  M is of type []S, O is of type ()T and S <: T, or
              1.8.3  M is of type ()S, O is of type []T and S <: T, or
              1.9. If M is erased, O is erased. If O is erased, M is erased or inline.
              1.10.  If O is inline (and deferred, otherwise O would be final), M must be inline
              1.11.  If O is a Scala-2 macro, M must be a Scala-2 macro.
              1.12.  Under -source future, if O is a val parameter, M must be a val parameter
                     that passes its value on to O.
              1.13.  If O is non-experimental, M must be non-experimental.
              1.14.  If O has @publicInBinary, M must have @publicInBinary.
              1.15.  If O is non-preview, M must be non-preview
            2. Check that only abstract classes have deferred members
            3. Check that concrete classes do not have deferred definitions
               that are not implemented in a subclass.
            4. Check that every member with an `override` modifier
               overrides some other member.
            TODO check that classes are not overridden
            TODO This still needs to be cleaned up; the current version is a straight port of what was there
                 before, but it looks too complicated and method bodies are far too large.

             @param makeOverridingPairsChecker A function for creating a OverridePairsChecker instance
                                              from the class symbol and the self type
        """
        _self_ = clazz.thisType
        upwardsSelf = upwardsThisType(clazz)
        var hasErrors := False
        case class MixinOverrideError(member: Symbol, msg: Message)
        mixinOverrideErrors = new mutable.ListBuffer[MixinOverrideError]

        def clazzNamePos =
            """ Returns a `SourcePosition` containing the full span (with the correct
                end) of the class name.
            """
            if clazz.name == tpnme.ANON_CLASS: clazz.srcPos
            else:
                clazzNameEnd = clazz.srcPos.span.start + clazz.name.stripModuleClassSuffix.lastPart.length
                clazz.srcPos.sourcePos.copy(span = clazz.srcPos.span.withEnd(clazzNameEnd))

        def isEnumAnonCls =
            """ True when `clazz` is the synthetic anonymous class generated for an
                enum case (either a simple case via `$new` or a parameterized one
                marked with `EnumCase`).
            """
            #[ courtesy of Checking.checkEnum ]# clazz.isAnonymousClass and clazz.owner.isTerm
            and (clazz.owner.isAllOf(EnumCase) or (clazz.owner.name `eq` nme.DOLLAR_NEW) and clazz.owner.isAllOf(Private | Synthetic))

        def classErrorPositions: List[util.SrcPos] =
            """ Positions at which to report a "needs to be abstract" / "object creation
                impossible" error for `clazz`. Normally a single position pointing at
                the class name; for enum-case anonymous classes the error is moved to
                the case definition(s) so the user sees it on `case Foo` rather than on
                the synthetic `$anon`.
            """
            if not isEnumAnonCls: clazzNamePos :: Nil
            else if clazz.owner.isAllOf(EnumCase): clazz.owner.srcPos :: Nil
            else:
                e = clazz.parentSyms.head
                e.children.filter(_.info.typeSymbol == e).map(_.srcPos)

        def printMixinOverrideErrors(): Unit =
            match mixinOverrideErrors.toList:
            case Nil: ()
            case List(MixinOverrideError(_, msg)): report.error(msg, clazz.srcPos)
            case MixinOverrideError(member, msg) :: others:
                others1 = others.map(_.member).filter(_.name != member.name).distinct

                def othersMsg =
                    others1 = others.map(_.member).filter(_.name != member.name).map(_.show).distinct
                    if (others1.isEmpty): "" else: i";\nother members with override errors are:: {others1}%, %"

                report.error(msg.append(othersMsg), clazz.srcPos)

        def infoString(sym: Symbol) = err.infoString(sym, _self_, showLocation = sym.owner != clazz)
        def infoStringWithLocation(sym: Symbol) = err.infoString(sym, _self_, showLocation = True)

        def isInheritedAccessor(mbr: Symbol, other: Symbol): Boolean =
            mbr.`is`(ParamAccessor) and:
                next = ParamForwarding.inheritedAccessor(mbr)
                next == other or isInheritedAccessor(next, other)

        def incompatibleRepeatedParam(member: Symbol, other: Symbol): Boolean =
            """ Detect any param section where params in last position do not agree isRepeatedParam."""
            def loop(mParamInfoss: List[List[Type]], oParamInfoss: List[List[Type]]): Boolean =
                match mParamInfoss:
                case Nil: False
                case h :: t:
                    match oParamInfoss:
                    case Nil: False
                    case h2 :: t2:
                        h.nonEmpty and h2.nonEmpty and h.last.isRepeatedParam != h2.last.isRepeatedParam or loop(t, t2)

            member.`is`(Method, butNot = JavaDefined) and other.`is`(Method, butNot = JavaDefined)
            and atPhase(typerPhase)(loop(member.info.paramInfoss, other.info.paramInfoss))

        checker =
            if makeOverridingPairsChecker == None: OverridingPairsChecker(clazz, _self_)
            else: makeOverridingPairsChecker(clazz, _self_)

        def isMarkedOverride(sym: Symbol) =
            sym.isAnyOverride or sym.hasAnnotation(defn.UncheckedOverrideAnnot)

        #[ Check that all conditions for overriding `other` by `member`
         * of class `clazz` are met.
        ]#
        def checkOverride(member: Symbol, other: Symbol): Unit =
            def isInlinedFromInlineTrait = other.owner.isAllOf(InlineTrait) and member.`is`(Synthetic)

            def memberType(_self_ : Type) =
                if (member.isClass): TypeAlias(member.typeRef.etaExpand) else: _self_.memberInfo(member)

            def otherType(_self_ : Type) = _self_.memberInfo(other)
            var memberTp := memberType(_self_)
            var otherTp := otherType(_self_)
            match checker.adaptOverridePair(member, memberTp, otherTp):
            case Some((mtp, otp)):
                memberTp := mtp
                otherTp := otp
            case `None`: ()
            refcheck.println(i"check override {infoString(member)} overriding {infoString(other)}")
            def noErrorType = not memberTp.isErroneous and not otherTp.isErroneous

            def overrideErrorMsg(core: Context ?=> String, compareTypes: Boolean = False): Message =
                val (mtp, otp) = if compareTypes: (memberTp, otherTp) else: (NoType, NoType)
                OverrideError(core, _self_, member, other, mtp, otp)

            def compatTypes(memberTp: Type, otherTp: Type): Boolean =
                try:
                    isOverridingPair(
                        member,
                        memberTp,
                        other,
                        otherTp,
                        fallBack = warnOnMigration(overrideErrorMsg("no longer has compatible type"), (if member.owner == clazz: member else: clazz).srcPos, version = `3.0`)
                    )
                except MissingType as ex:
                    # can happen when called with upwardsSelf as qualifier of memberTp and otherTp,
                    # because in that case we might access types that are not members of the qualifier.
                    False

            # `matches` does not perform box adaptation so the result here would be
            # spurious during capture checking.
            #
            # Instead of parameterizing `matches` with the function for subtype checking
            # with box adaptation, we simply ignore capture annotations here.
            # This should be safe since the compatibility under box adaptation is already
            # checked.
            def trueMatch: Boolean =
                """ Do types of term members `member` and `other` as seen from `self` match?
                    If not we treat them as not a real override and don't issue override
                    error messages. Also, bridges are not generated in this case.
                    Type members are always assumed to match.
                """
                member.isType or withMode(Mode.IgnoreCaptures)(memberTp.matches(otherTp))

            def emitOverrideError(fullmsg: Message) =
                if not (hasErrors and member.`is`(Synthetic) and member.`is`(Module) or member.isDummyCaptureParam):
                    # suppress errors relating to synthetic companion objects and capture parameters if other override
                    # errors (e.g. relating to the companion class) have already been reported.
                    if (member.owner == clazz): report.error(fullmsg, member.srcPos)
                    else: mixinOverrideErrors += new MixinOverrideError(member, fullmsg)
                    hasErrors := True

            def overrideError(msg: String, compareTypes: Boolean = False) =
                if trueMatch and noErrorType: emitOverrideError(overrideErrorMsg(msg, compareTypes))

            def overrideDeprecation(annot: Annotation, member: Symbol, other: Symbol): Unit =
                if not CrossVersionChecks.skipDeprecation(member):
                    message =
                        annot.argumentConstantString(0).filter(_.nonEmpty).getOrElse:
                            s"{infoString(member)} should be removed or renamed."

                    since = annot.argumentConstantString(1).filter(_.nonEmpty).map(" since " + _).getOrElse("")

                    composed =
                        em"overriding {infoStringWithLocation(other)} is deprecated{since};\n                |  {message}"

                    pos = if member.owner == clazz: member.srcPos else: clazz.srcPos
                    report.deprecationWarning(msg = composed, pos, origin = other.showFullName)

            def autoOverride(sym: Symbol) =
                sym.`is`(Synthetic) and (desugar.isDesugaredCaseClassMethodName(member.name) or #[ such names are added automatically, can't have an override preset. ]# sym.`is`(Module))
            # synthetic companion

            def overrideAccessError() =
                report.log(i"member: {member.showLocated} {member.flagsString}")  # DEBUG
                report.log(i"other: {other.showLocated} {other.flagsString}")  # DEBUG
                otherAccess = (other.flags & AccessFlags).flagsString
                overrideError:
                    "has weaker access privileges; it should be " + (if (otherAccess == ""): "public" else: "at least " + otherAccess)

            def overrideTargetNameError() =
                otherTargetName = i"@targetName({other.targetName})"
                if not isInlinedFromInlineTrait:
                    if member.hasTargetName(member.name):
                        overrideError(i"misses a target name annotation {otherTargetName}")
                    else if other.hasTargetName(other.name):
                        overrideError:
                            i"should not have a @targetName annotation since the overridden member hasn't one either"
                    else: overrideError(i"has a different target name annotation; it should be {otherTargetName}")

            #Console.println(infoString(member) + " overrides " + infoString(other) + " in " + clazz);//DEBUG

            #[ Is the intersection between given two lists of overridden symbols empty? ]#
            def intersectionIsEmpty(syms1: Iterator[Symbol], syms2: Iterator[Symbol]) =
                not syms1.exists(syms2.toSet.contains)

            # o: public | protected        | package-protected  (aka java's default access)
            # ^-may be overridden by member with access privileges-v
            # m: public | public/protected | public/protected/package-protected-in-same-package-as-o

            if (member.`is`(Private)): #[ (1.1) ]# overrideError("has weaker access privileges; it should not be private")

            # todo: align accessibility implication checking with isAccessible in Contexts
            def isOverrideAccessOK =
                def protectedOK = not other.`is`(Protected) or member.`is`(Protected)  # if o is protected, so is m

                def accessBoundaryOK =
                    ob = other.accessBoundary(member.owner)
                    mb = member.accessBoundary(member.owner)

                    # restriction isLocalToBlock because companionModule fails under -from-tasty (#14508)
                    def companionBoundaryOK =
                        ob.isClass and not ob.isLocalToBlock and mb.`is`(Module)
                        and (ob.companionModule `eq` mb.companionModule)

                    ob.isContainedIn(mb) or companionBoundaryOK  # m relaxes o's access boundary,

                def otherIsJavaProtected = other.isAllOf(JavaProtected)  # or o is Java defined and protected (see #3946)
                member.isPublic or protectedOK and (accessBoundaryOK or otherIsJavaProtected)
            end isOverrideAccessOK

            if not member.hasTargetName(other.targetName): overrideTargetNameError()
            else if not isOverrideAccessOK: overrideAccessError()
            else if (other.isClass):
                # direct overrides were already checked on completion (see Checking.chckWellFormed)
                # the test here catches indirect overriddes between two inherited base types.
                overrideError("cannot be used here - class definitions cannot be overridden")
            else if (other.isOpaqueAlias and not isInlinedFromInlineTrait):
                # direct overrides were already checked on completion (see Checking.chckWellFormed)
                # the test here catches indirect overriddes between two inherited base types.
                overrideError("cannot be used here - opaque type aliases cannot be overridden")
            else if (not other.`is`(Deferred) and member.isClass):
                overrideError("cannot be used here - classes can only override abstract types")
            else if (other.isEffectivelyFinal and not isInlinedFromInlineTrait):
                #[ (1.2) ]# overrideError(i"cannot override final member {other.showLocated}")
            else if (other.isEffectivelySealed and not isInlinedFromInlineTrait) and member.owner.associatedFile != other.owner.associatedFile and not Feature.adhocExtensionsEnabled:
                overrideError:
                    i"cannot override {other.showLocated} in separate source file because\n             |it is not declared open.\n             |\n             |(This restriction may be lifted by enabling the language import\n             |`adhocExtensions` in the source file of the overriding definition)"
            else if (member.`is`(ExtensionMethod) and not other.`is`(ExtensionMethod)):
                #[ (1.3) ]# overrideError("is an extension method, cannot override a normal method")
            else if (other.`is`(ExtensionMethod) and not member.`is`(ExtensionMethod)):
                #[ (1.3) ]# overrideError("is a normal method, cannot override an extension method")
            else if (not other.`is`(Deferred) or other.isAllOf(Given | HasDefault)) and not member.`is`(Deferred) and not other.name.`is`(DefaultGetterName) and not isMarkedOverride(member):
                # deferred givens have flags Given, HasDefault and Deferred set. These
                # need to be checked for overriding as if they were concrete members

                # Exclusion for default getters, fixes SI-5178. We cannot assign the Override flag to
                # the default getter: one default getter might sometimes override, sometimes not. Example in comment on ticket.
                # Also exclusion for implicit shortcut methods
                # Also excluded under Scala2 mode are overrides of default methods of Java traits.
                if (autoOverride(member) or other.owner.isAllOf(JavaInterface) and warnOnMigration(em"`override` modifier required when a Java 8 default method is re-implemented", member.srcPos, version = `3.0`)):  # OK, don't complain about type aliases which are equal
                    member.setFlag(Override)
                else if (member.isType and _self_.memberInfo(member) =:= _self_.memberInfo(other)): ()
                else if member.owner != clazz and other.owner != clazz and not other.owner.derivesFrom(member.owner):
                    overrideError:
                        s"{clazz} inherits conflicting members:\n  " + infoStringWithLocation(other) + "  and\n  " + infoStringWithLocation(member) + "\n(Note: this can be resolved by declaring an override in " + clazz + ".)"
                else if member.`is`(Exported): overrideError("cannot override since it comes from an export")
                else if incompatibleRepeatedParam(member, other):
                    report.error(DoubleDefinition(member, other, clazz), member.srcPos)
                else: overrideError("needs `override` modifier")
            else if (other.`is`(AbsOverride) and other.isIncompleteIn(clazz) and not member.`is`(AbsOverride)):
                overrideError("needs `abstract override` modifiers")
            else if isMarkedOverride(member) and other.isMutableVarOrAccessor and not isInlinedFromInlineTrait:
                overrideError("cannot override a mutable variable")
            else if isMarkedOverride(member) and not (member.owner.thisType.baseClasses.exists(_.isSubClass(other.owner))) and not member.`is`(Deferred) and not other.`is`(Deferred) and intersectionIsEmpty(member.extendedOverriddenSymbols, other.extendedOverriddenSymbols):
                overrideError:
                    "cannot override a concrete member without a third member that's overridden by both " + "(this rule is designed to prevent ``accidental overrides'')"
            else if (other.isStableMember and not member.isStableMember):
                #[ (1.5) ]# overrideError("needs to be a stable, immutable value")
            else if (member.`is`(ModuleVal) and not other.isRealMethod and not other.isOneOf(DeferredOrLazy)):
                overrideError("may not override a concrete non-lazy value")
            else if (member.`is`(Lazy, butNot = Module) and not other.isRealMethod and not other.`is`(Lazy) and not warnOnMigration(overrideErrorMsg("may not override a non-lazy value"), member.srcPos, version = `3.0`)):
                overrideError("may not override a non-lazy value")
            else if (other.`is`(Lazy) and not other.isRealMethod and not member.`is`(Lazy)):
                overrideError("must be declared lazy to override a lazy value")
            else if (member.`is`(Erased) and not other.`is`(Erased)):
                #[ (1.9) ]# overrideError("is erased, cannot override non-erased member")
            else if (other.`is`(Erased) and not member.isOneOf(Erased | Inline)):
                #[ (1.9) ]# overrideError("is not erased, cannot override erased member")
            else if member.isUpdateMethod and not other.`is`(Mutable):
                overrideError(i"is an update method, cannot override a read-only method")
            else if other.`is`(Inline) and not member.`is`(Inline):
                #[ (1.10) ]# overrideError("is not inline, cannot implement an inline method")
            else if (other.isScala2Macro and not member.isScala2Macro):
                #[ (1.11) ]# overrideError("cannot be used here - only Scala-2 macros can override Scala-2 macros")
            else if:
                not compatTypes(memberTp, otherTp) and not member.`is`(Tracked) and:
                    # Tracked members need to be excluded since they are abstract type members with
                    # singleton types. Concrete overrides usually have a wider type.
                    # TODO: Should we exclude all refinements inherited from parents?

                    var memberTpUp := memberType(upwardsSelf)
                    var otherTpUp := otherType(upwardsSelf)
                    match checker.adaptOverridePair(member, memberTpUp, otherTpUp):
                    case Some((mtp, otp)):
                        memberTpUp := mtp
                        otherTpUp := otp
                    case _: ()
                    not compatTypes(memberTpUp, otherTpUp)
            : overrideError("has incompatible type", compareTypes = True)
            else if (member.targetName != other.targetName):
                if (other.targetName != other.name):
                    overrideError:
                        i"needs to be declared with @targetName({"\""}{other.targetName}{"\""}) so that external names match"
                else: overrideError("cannot have a @targetName annotation since external names would be different")
            else if other.`is`(ParamAccessor) and not isInheritedAccessor(member, other) and not member.`is`(Tracked) and not other.owner.isInlineTrait:
                #[ (1.12) ]# report.errorOrMigrationWarning(
                    em"cannot override val parameter {other.showLocated}",
                    member.srcPos,
                    MigrationVersion.OverrideValParameter
                )
            else if not other.isExperimental and member.hasAnnotation(defn.ExperimentalAnnot):
                #[ (1.13) ]# overrideError("may not override non-experimental member")
            else if not member.hasAnnotation(defn.PublicInBinaryAnnot) and other.hasAnnotation(defn.PublicInBinaryAnnot):
                #[ (1.14) ]# overrideError("also needs to be declared with @publicInBinary")
            else if not other.isPreview and member.hasAnnotation(defn.PreviewAnnot):
                #[ (1.15) ]# overrideError("may not override non-preview member")
            else:
                other.getAnnotation(defn.DeprecatedOverridingAnnot).foreach(overrideDeprecation(_, member, other))
            # see remark on tracked members above
            # Allow inline traits to override val params because we prune the params from the parent traits later so they need to live in the children.
        end checkOverride

        checker.checkAll(checkOverride)
        printMixinOverrideErrors()
        # Verifying a concrete class has nothing unimplemented.
        if (not clazz.isOneOf(AbstractOrTrait)):
            abstractErrors = new mutable.ListBuffer[String]
            concreteClassUnimplementedMethodError = new mutable.ListBuffer[Message]

            def abstractErrorMessage =
                # a little formatting polish
                if (abstractErrors.size <= 2): abstractErrors.mkString(" ")
                else: abstractErrors.tail.mkString(abstractErrors.head + ":\n", "\n", "")

            def abstractClassError(msg: String): Unit =
                def prelude =
                    local:
                        if (clazz.isAnonymousClass or clazz.`is`(Module)): "object creation impossible"
                        else if clazz.`is`(Synthetic): "instance cannot be created"
                        else: s"{clazz} needs to be abstract"
                    + ", since"

                if (abstractErrors.isEmpty): abstractErrors ++= List(prelude, msg) else: abstractErrors += msg

            def ignoreDeferred(mbr: Symbol): Boolean = RefChecks.ignoreDeferred(clazz, mbr)
            def isImplemented(mbr: Symbol) = implementationOf(clazz, mbr).exists

            def lastOverrides(syms: List[Symbol]): List[Symbol] =
                """ Filter out symbols from `syms` that are overridden by a symbol appearing later in the list.
                    Symbols that are not overridden are kept.
                """
                deduplicated =
                    syms.foldLeft(List.empty[Symbol]):
                        case (acc, sym) if acc.exists(s => isOverridingPair(s, sym, clazz.thisType)): acc
                        case (acc, sym): sym :: acc

                deduplicated.reverse

            def missingTermSymbols: List[Symbol] =
                """ The term symbols in this class and its baseclasses that are
                    abstract in this class. We can't use memberNames for that since
                    a concrete member might have the same signature as an abstract
                    member in a base class, yet might not override it.
                """
                buf = new mutable.ListBuffer[Symbol]
                for bc in clazz.baseClasses:
                    for sym in bc.info.decls.toList:
                        if sym.`is`(DeferredTerm) and not isImplemented(sym) and not ignoreDeferred(sym): buf += sym
                buf.toList

            # 2. Check that only abstract classes have deferred members
            def checkNoAbstractMembers(): Unit =
                # Avoid spurious duplicates: first gather any missing members.
                missing = missingTermSymbols
                # Group missing members by the name of the underlying symbol,
                # to consolidate getters and setters.
                grouped = missing.groupBy(_.underlyingSymbol.name)

                def isDuplicateSetter(sym: Symbol): Boolean =
                    sym.isSetter and:
                        field = sym.accessedFieldOrGetter
                        grouped.getOrElse(field.name, Nil).contains(field)

                missingMethods =
                    grouped.toList.flatMap:
                        case (name, syms):  # Avoid reporting override error for both `x` and setter `x_=`
                            lastOverrides(syms).filterConserve(not isDuplicateSetter(_)).distinctBy(_.signature)
                        # Avoid duplication for similar definitions (#19731)

                def stubImplementations: List[String] =
                    missingMethods.sortBy(_.name.toString).map: sym =>
                        sym.asSeenFrom(clazz.thisType).mapInfo(_.withCleanParamNames).showDcl + " = ???"

                if missingMethods.isEmpty: return

                lazy val actions =
                    createAddMissingMethodsAction(clazz, stubImplementations) ++ createMakeClassAbstractAction(clazz)

                if missingMethods.size > 1:
                    concreteClassUnimplementedMethodError += ConcreteClassHasUnimplementedMethods(clazz, missingMethods, addendum = "", actions)
                    return
                for member in missingMethods:
                    def showDclAndLocation(sym: Symbol) =
                        s"{sym.mapInfo(_.withCleanParamNames).showDcl} in {sym.owner.showLocated}"

                    def undefined(msg: String) =
                        addendum = if msg.isEmpty: "" else: s" {msg}"
                        concreteClassUnimplementedMethodError += ConcreteClassHasUnimplementedMethods(clazz, missingMethods, addendum, actions)

                    underlying = member.underlyingSymbol
                    # Give a specific error message for abstract vars based on why it fails:
                    # It could be unimplemented, have only one accessor, or be uninitialized.
                    if underlying.isMutableVarOrAccessor:
                        isMultiple = grouped.getOrElse(underlying.name, Nil).size > 1
                        # If both getter and setter are missing, squelch the setter error.
                        if (member.isSetter and isMultiple): ()
                        else:
                            undefined:
                                if (member.isSetter): "\n(Note that an abstract var requires a setter in addition to the getter)"
                                else if (member.isGetter and not isMultiple):
                                    "\n(Note that an abstract var requires a getter in addition to the setter)"
                                else: err.abstractVarMessage(member)
                    else if (underlying.`is`(Method)):
                        # If there is a concrete method whose name matches the unimplemented
                        # abstract method, and a cursory examination of the difference reveals
                        # something obvious to us, let's make it more obvious to them.
                        abstractParams = underlying.info.firstParamTypes
                        matchingName = clazz.info.nonPrivateMember(underlying.name).alternatives

                        matchingArity =
                            matchingName `filter` (m => not m.symbol.`is`(Deferred) and m.info.firstParamTypes.length == abstractParams.length)

                        match matchingArity:
                        # So far so good: only one candidate method
                        case concrete :: Nil:
                            mismatches =
                                abstractParams.zip(concrete.info.firstParamTypes).filterNot:
                                    case (x, y): x =:= y

                            match mismatches:
                            # Only one mismatched parameter: say something useful.
                            case (pa, pc) :: Nil:
                                abstractSym = pa.typeSymbol
                                concreteSym = pc.typeSymbol

                                def subclassMsg(c1: Symbol, c2: Symbol) =
                                    s"{c1.showLocated} is a subclass of {c2.showLocated}, but method parameter types must match exactly."

                                addendum =
                                    if (abstractSym == concreteSym):
                                        match (pa.typeConstructor, pc.typeConstructor):
                                        case (TypeRef(pre1, _), TypeRef(pre2, _)):
                                            if (pre1 =:= pre2): "their type parameters differ"
                                            else: "their prefixes (i.e. enclosing instances) differ"
                                        case _: ""
                                    else if abstractSym.isSubClass(concreteSym): subclassMsg(abstractSym, concreteSym)
                                    else if concreteSym.isSubClass(abstractSym): subclassMsg(concreteSym, abstractSym)
                                    else: ""

                                undefined:
                                    s"\n                                 |(Note that\n                                 | parameter {pa.show} in {showDclAndLocation(underlying)} does not match\n                                 | parameter {pc.show} in {showDclAndLocation(concrete.symbol)}\n                                 | {addendum})".stripMargin
                            case xs:
                                undefined:
                                    if concrete.symbol.`is`(AbsOverride):
                                        s"\n(The class implements {showDclAndLocation(concrete.symbol)} but that definition still needs an implementation)"
                                    else:
                                        s"\n(The class implements a member with a different type: {showDclAndLocation(concrete.symbol)})"
                        case Nil: undefined("")
                        case concretes:
                            undefined:
                                s"\n(The class implements members with different types: {concretes.map(c => showDclAndLocation(c.symbol))}%\n  %)"
                    else: undefined("")

            # 3. Check that concrete classes do not have deferred definitions
            # that are not implemented in a subclass.
            # Note that this is not the same as (2); In a situation like
            #
            # class C { def m: Int = 0}
            # class D extends C { def m: Int }
            #
            # (3) is violated but not (2).
            def checkNoAbstractDecls(bc: Symbol): Unit =
                for decl in bc.info.decls:
                    if (decl.`is`(Deferred)):
                        impl = withMode(Mode.IgnoreCaptures)(decl.matchingMember(clazz.thisType))
                        if (impl == NoSymbol or decl.owner.isSubClass(impl.owner)) and not ignoreDeferred(decl):
                            impl1 = clazz.thisType.nonPrivateMember(decl.name)  # DEBUG
                            report.log(i"{impl1}: {impl1.info}")  # DEBUG
                            report.log(i"{clazz.thisType.memberInfo(decl)}")  # DEBUG
                            abstractClassError:
                                "there is a deferred declaration of " + infoString(decl) + " which is not implemented in a subclass" + err.abstractVarMessage(decl)
                if (bc.asClass.superClass.`is`(Abstract)): checkNoAbstractDecls(bc.asClass.superClass)

            # Check that every term member of this concrete class has a symbol that matches the member's type
            # Member types are computed by intersecting the types of all members that have the same name
            # and signature. But a member selection will pick one particular implementation, according to
            # the rules of overriding and linearization. This method checks that the implementation has indeed
            # a type that subsumes the full member type.
            def checkMemberTypesOK() =
                # First compute all member names we need to check in `membersToCheck`.
                # We do not check
                #  - types
                #  - synthetic members or bridges
                #  - members in other concrete classes, since these have been checked before
                #    (this is done for efficiency)
                #  - members in a prefix of inherited parents that all come from Java or Scala2
                #    (this is done to avoid false positives since Scala2's rules for checking are different)
                membersToCheck = new mutable.HashSet[Name](4096, mutable.HashSet.defaultLoadFactor)
                seenClasses = new mutable.HashSet[Symbol](256, mutable.HashSet.defaultLoadFactor)

                def addDecls(cls: Symbol): Unit =
                    if (not seenClasses.contains(cls)):
                        seenClasses += cls
                        for mbr in cls.info.decls:
                            if (mbr.isTerm and not mbr.isOneOf(Synthetic | Bridge) and mbr.memberCanMatchInheritedSymbols and not membersToCheck.contains(mbr.name)):
                                membersToCheck += mbr.name
                        cls.info.parents.map(_.classSymbol).filter(_.isOneOf(AbstractOrTrait)).dropWhile(_.isOneOf(JavaDefined | Scala2x)).foreach:
                            addDecls

                addDecls(clazz)
                # For each member, check that the type of its symbol, as seen from `self`
                # can override the info of this member
                withMode(Mode.IgnoreCaptures):
                    for name in membersToCheck:
                        for mbrd in _self_.member(name).alternatives:
                            mbr = mbrd.symbol
                            mbrType = mbr.info.asSeenFrom(_self_, mbr.owner)
                            if (not mbrType.overrides(mbrd.info, matchLoosely = True)):
                                report.errorOrMigrationWarning(
                                    em"{mbr.showLocated} is not a legal implementation of `{name}` in {clazz}\n                      |  its type             {mbrType}\n                      |  does not conform to  {mbrd.info}",
                                    (if (mbr.owner == clazz): mbr else: clazz).srcPos,
                                    MigrationVersion.Scala2to3
                                )

            def checkCaseClassInheritanceInvariant() =
                """ Check that inheriting a case class does not constitute a variant refinement
                    of a base type of the case class. It is because of this restriction that we
                    can assume invariant refinement for case classes in `constrainPatternType`.
                """
                for caseCls in clazz.info.baseClasses.tail.find(_.`is`(Case)):
                    for baseCls in caseCls.info.baseClasses.tail:
                        if baseCls.typeParams.exists(_.paramVarianceSign != 0):
                            for problem in variantInheritanceProblems(baseCls, caseCls, i"base {baseCls}", "case "):
                                val withExplain = problem.appendExplanation:
                                    "Refining a basetype of a case class is not allowed.\n              |This is a limitation that enables better GADT constraints in case class patterns".stripMargin
                                report.errorOrMigrationWarning(withExplain, clazz.srcPos, MigrationVersion.Scala2to3)

            checkNoAbstractMembers()
            if (abstractErrors.isEmpty and concreteClassUnimplementedMethodError.isEmpty):
                checkNoAbstractDecls(clazz)
            if abstractErrors.nonEmpty:
                msg = abstractErrorMessage
                classErrorPositions.foreach(report.error(msg, _))
            for message in concreteClassUnimplementedMethodError:
                for pos in classErrorPositions: report.error(message, pos)
            checkMemberTypesOK()
            checkCaseClassInheritanceInvariant()
        if (not clazz.`is`(Trait) and checker.checkInheritedTraitParameters):
            # check that parameterized base classes and traits are typed in the same way as from the superclass
            # I.e. say we have
            #
            #    Sub extends Super extends* Base
            #
            # where `Base` has value parameters. Enforce that
            #
            #    Sub.thisType.baseType(Base)  =:=  Sub.thisType.baseType(Super).baseType(Base)
            #
            # This is necessary because parameter values are determined directly or indirectly
            # by `Super`. So we cannot pretend they have a different type when seen from `Sub`.
            def checkParameterizedTraitsOK() =
                mixins = clazz.mixins
                for cls in clazz.info.baseClasses.tail:
                    if cls.paramAccessors.nonEmpty and not mixins.contains(cls):
                        for problem in variantInheritanceProblems(cls, clazz.asClass.superClass, i"parameterized base {cls}", "super"):
                            report.error(problem, clazz.srcPos)

            checkParameterizedTraitsOK()

        def variantInheritanceProblems(baseCls: Symbol, middle: Symbol, baseStr: String, middleStr: String): Option[Message] =
            """ Check that `site` does not inherit conflicting generic instances of `baseCls`,
                when doing a direct base type or going via intermediate class `middle`. I.e, we require:

                   site.baseType(baseCls)  =:=  site.baseType(middle).baseType(baseCls)

                Return an optional by name error message if this test fails.
            """
            superBT = _self_.baseType(middle)
            thisBT = _self_.baseType(baseCls)
            combinedBT = superBT.baseType(baseCls)
            if (combinedBT =:= thisBT): `None`  # ok
            else:
                Some:
                    em"illegal inheritance: {clazz} inherits conflicting instances of {baseStr}.\n              |\n              |  Direct basetype: {thisBT}\n              |  Basetype via {middleStr}{middle}: {combinedBT}"

        #[ Returns whether there is a symbol declared in class `inclazz`
           * (which must be different from `clazz`) whose name and type
           * seen as a member of `class.thisType` matches `member`'s.
        ]#
        def hasMatchingSym(inclazz: Symbol, member: Symbol): Boolean =
            def isSignatureMatch(sym: Symbol) =
                sym.isType or:
                    _self_ = clazz.thisType
                    sym.asSeenFrom(_self_).matches(member.asSeenFrom(_self_))
                    and not incompatibleRepeatedParam(sym, member)

            #[ The rules for accessing members which have an access boundary are more
               * restrictive in java than scala.  Since java has no concept of package nesting,
               * a member with "default" (package-level) access can only be accessed by members
               * in the exact same package.  Example:
               *
               *   package a.b;
               *   public class JavaClass { void foo() { } }
               *
               * The member foo() can be accessed only from members of package a.b, and not
               * nested packages like a.b.c.  In the analogous scala class:
               *
               *   package a.b
               *   class ScalaClass { private[b] def foo() = () }
               *
               * The member IS accessible to classes in package a.b.c.  The javaAccessCheck logic
               * is restricting the set of matching signatures according to the above semantics.
            ]#
            def javaAccessCheck(sym: Symbol) =  # not a java defined member  # no access boundary  # marked protected in java, thus accessible to subclasses  # exact package match
                not inclazz.`is`(JavaDefined) or not sym.privateWithin.exists or sym.`is`(Protected)
                or sym.privateWithin == member.enclosingPackageClass

            def classDecls = inclazz.info.nonPrivateDecl(member.name)
            (inclazz != clazz)
            and classDecls.hasAltWith(d => isSignatureMatch(d.symbol) and javaAccessCheck(d.symbol))

        # 4. Check that every defined member with an `override` modifier overrides some other member.
        for member in clazz.info.decls:
            if member.isAnyOverride and not clazz.thisType.baseClasses.exists(hasMatchingSym(_, member)):
                if (checks != noPrinter):
                    for bc in clazz.info.baseClasses.tail:
                        sym = bc.info.decl(member.name).symbol
                        if (sym.exists): checks.println(i"{bc} has {sym}: {clazz.thisType.memberInfo(sym)}")
                nonMatching = clazz.info.member(member.name).altsWith(alt => alt.owner != clazz)
                match nonMatching:
                case Nil: report.error(OverridesNothing(member), member.srcPos)
                case ms: report.error(OverridesNothingButNameExists(member, ms), member.srcPos)
                member.resetFlag(Override)
                member.resetFlag(AbsOverride)

    def checkNoPrivateOverrides(sym: Symbol)(using Context): Unit =  # in these cases we'll produce a getter later
        """ Check that we do not "override" anything with a private method
            or something that becomes a private method. According to the Scala
            modeling this is non-sensical since private members don't override.
            But Java and the JVM disagree, if the private member is a method.
            A test case is neg/i7926b.scala.
            Note: The compiler could possibly silently rename the offending private
            instead of flagging it as an error. But that might mean we see some
            surprising names at runtime. E.g. in neg/i4564a.scala, a private
            case class `apply` method would have to be renamed to something else.
        """
        if sym.maybeOwner.isClass and sym.`is`(Private) and (sym.isOneOf(MethodOrLazyOrMutable) or not sym.`is`(Local)) and not sym.isConstructor:
            cls = sym.owner.asClass
            for bc in cls.baseClasses.tail:
                var other := sym.matchingDecl(bc, cls.thisType)
                if not other.exists and sym.targetName != sym.name:
                    other := sym.matchingDecl(bc, cls.thisType, sym.targetName)
                if other.exists: report.error(em"private {sym} cannot override {other.showLocated}", sym.srcPos)
    end checkNoPrivateOverrides

    def checkVolatile(sym: Symbol)(using Context): Unit =
        if sym.isVolatile and not sym.`is`(Mutable): report.warning(VolatileOnVal(), sym.srcPos)

    def checkUnaryMethods(sym: Symbol)(using Context): Unit =
        """ Check that unary method definition do not receive parameters.
            They can only receive inferred parameters such as type parameters and implicit parameters.
        """
        def checkParameters(tpe: Type): Unit =
            """ Check that the only term parameters are contextual or implicit"""
            match tpe:
            case (tpe: MethodType):
                if tpe.isImplicitMethod or tpe.isContextualMethod: checkParameters(tpe.resType)
                else:
                    what =
                        if tpe.paramNames.isEmpty: "empty parameter list.\n\nPossible fix: remove the `()` arguments."
                        else: "parameters"

                    report.warning(s"unary_<op> method cannot take {what}", sym.sourcePos)
            case (tpe: PolyType): checkParameters(tpe.resType)
            case _: ()

        # ok

        def checkExtensionParameters(tpe: Type): Unit =
            """ Skip leading type and contextual parameters, then skip the
                self parameter, and finally check the parameter
            """
            match tpe:
            case (tpe: MethodType):
                assert(tpe.paramNames.length == 1)
                if tpe.isContextualMethod: checkExtensionParameters(tpe.resType) else: checkParameters(tpe.resType)
            case (tpe: PolyType): checkExtensionParameters(tpe.resType)

        def isUnaryPrefixName(name: Name) =
            match name:
            case (name: SimpleName): name.startsWith("unary_") and nme.raw.isUnary(name.drop(6))
            case _: False

        if isUnaryPrefixName(sym.name):
            if sym.`is`(Extension) or sym.name.`is`(ExtMethName):
                # if is method from `extension` or value class
                checkExtensionParameters(sym.info)
            else: checkParameters(sym.info)
    end checkUnaryMethods

    def checkExtensionMethods(sym: Symbol)(using Context): Unit =
        """ Check that an extension method is not hidden, i.e., that it is callable as an extension method.

            For example, it is not possible to define a type-safe extension `contains` for `Set`,
            since for any parameter type, the existing `contains` method will compile and would be used.

            An extension method is hidden if it does not offer a parameter that is not subsumed
            by the corresponding parameter of the member with the same name (or of all alternatives of an overload).

            This check is suppressed if the method is an override of a deferred member
            (because the type of the receiver in the override may be a concrete type arg).

            If the receiver is an opaque alias, use its upper bound if it is not also opaque.
            (Member lookup would dealias, and the check must approximate an arbitrary use site.)

            If the extension method is parameterless, it is always hidden by a member of the same name.
            (Either the member is parameterless, or the reference is taken as the eta-expansion of the member.)

            This check is in lieu of a more expensive use-site check that an application failed to use an extension.
            That check would account for accessibility and opacity. As a limitation, this check considers
            only public members for which corresponding method parameters are either both opaque types or both not.
            It is intended to warn if the receiver type from a third-party library has been augmented with a member
            that nullifies an existing extension.

            If the member has a leading implicit parameter list, then the extension method must also have
            a leading implicit parameter list. The reason is that if the implicit arguments are inferred,
            either the member method is used or typechecking fails. If the implicit arguments are supplied
            explicitly and the member method is not applicable, the extension is checked, and its parameters
            must be implicit in order to be applicable.

            If the member does not have a leading implicit parameter list, then the argument cannot be explicitly
            supplied with `using`, as typechecking would fail. But the extension method may have leading implicit
            parameters, which are necessarily supplied implicitly in the application. The first non-implicit
            parameters of the extension method must be distinguishable from the member parameters, as described above.
        """
        if sym.`is`(Extension):
            atPhase(typerPhase):
                extension (tp: Type):
                    def explicit = Applications.stripImplicit(tp.stripPoly, wildcardOnly = True)

                    def hasImplicitParams =
                        match tp.stripPoly:
                        case (mt: MethodType): mt.isImplicitMethod
                        case _: False

                    def isParamLess =
                        match tp.stripPoly:
                        case (mt: MethodType): False
                        case _: True

                explicitInfo = sym.info.explicit  # consider explicit value params

                def memberHidesMethod(member: Denotation): Boolean =
                    methTp = explicitInfo.resultType  # skip leading implicits and the "receiver" parameter
                    if methTp.isParamLess: return True  # extension without parens is always hidden by a member of same name
                    memberIsImplicit = member.info.hasImplicitParams

                    inline def paramsCorrespond =
                        paramTps =
                            if memberIsImplicit: methTp.stripPoly.firstParamTypes else: methTp.explicit.firstParamTypes

                        memberParamTps = member.info.stripPoly.firstParamTypes
                        memberParamTps.corresponds(paramTps): (m, x) =>
                            m.typeSymbol.denot.isOpaqueAlias == x.typeSymbol.denot.isOpaqueAlias and (x `frozen_<:<` m)

                    memberIsImplicit and not methTp.hasImplicitParams or paramsCorrespond

                def targetOfHiddenExtension: Symbol =
                    receiver = explicitInfo.firstParamTypes.head.dealiasKeepOpaques.typeSymbol  # required for extension method, the putative receiver

                    target =
                        if receiver.isOpaqueAlias:
                            hi = receiver.info.hiBound.dealiasKeepOpaques
                            if hi.typeSymbol.isOpaqueAlias: NoType else: hi.typeSymbol.info  # use upper bound if not also opaque
                        else: receiver.info

                    if target.exists:
                        member =
                            target.nonPrivateMember(sym.name).filterWithPredicate: member =>
                                member.symbol.isPublic and memberHidesMethod(member)

                        if member.exists: receiver else: NoSymbol  # report the receiver not the target type where member was found
                    else: NoSymbol

                if sym.`is`(HasDefaultParams):
                    getterDenot =
                        receiverName = explicitInfo.firstParamNames.head
                        num = sym.info.paramNamess.flatten.indexWhere(_ == receiverName)
                        getterName = DefaultGetterName(sym.name.toTermName, num = num)
                        sym.owner.info.member(getterName)

                    if getterDenot.exists: report.warning(ExtensionHasDefault(sym), getterDenot.symbol.srcPos)
                if not sym.nextOverriddenSymbol.exists:
                    target = targetOfHiddenExtension
                    if target.exists: report.warning(ExtensionNullifiedByMember(sym, target), sym.srcPos)
    end checkExtensionMethods

    def checkPublicFlexibleTypes(sym: Symbol)(using Context): Unit =
        """ Check that public (and protected) methods/fields do not expose flexible types."""
        if ctx.explicitNulls and not ctx.isJava and sym.exists and sym.owner.isClass and not sym.owner.isAnonymousClass and not sym.owner.name.isReplWrapperName and not sym.isOneOf(JavaOrPrivateOrSynthetic | InlineProxy | Param | Exported):
            resTp = sym.info.finalResultType
            if resTp.existsPart(FlexibleType.isInstance(_), StopAt.Static):
                report.warning(
                    em"{sym.show} exposes a flexible type in its inferred result type {resTp}. Consider annotating the type explicitly",
                    sym.srcPos
                )

    private object checkImplicitNotFoundAnnotation:
        """ Verify that references in the user-defined `@implicitNotFound` message are valid.
            (i.e. they refer to a type variable that really occurs in the signature of the annotated symbol.)
        """
        def template(sd: SymDenotation)(using Context): Unit =
            """ Warns if the class or trait has an @implicitNotFound annotation
                with invalid type variable references.
            """
            checkReferences(sd)

        def defDef(sd: SymDenotation)(using Context): Unit =
            """ Warns if the def has parameters with an `@implicitNotFound` annotation
                with invalid type variable references.
            """
            for paramSymss in sd.paramSymss:
                for param in paramSymss:
                    if param.isTerm: checkReferences(param.denot)

        private object PositionedStringLiteralArgument:
            def unapply(tree: Tree): Option[(String, Span)] =
                match tree:
                case Literal(Constant(s: String)) as l: Some((s, l.span))
                case NamedArg(_, Literal(Constant(s: String)) as l): Some((s, l.span))
                case _: `None`

        private def checkReferences(sd: SymDenotation)(using Context): Unit =
            lazy val substitutableTypesNames =
                ErrorReporting.substitutableTypeSymbolsInScope(sd.symbol).map(_.denot.name.show)

            for annotation in sd.getAnnotation(defn.ImplicitNotFoundAnnot):
                for case PositionedStringLiteralArgument(msg, span) in annotation.argument(0):
                    forEachTypeVariableReferenceIn(msg):
                        case (ref, start):
                            if not substitutableTypesNames.contains(ref): reportInvalidReference(span, ref, start, sd)

        private def reportInvalidReference(span: Span, typeRef: String, variableOffsetinArgumentLiteral: Int, sd: SymDenotation)(using Context) =
            """ Reports an invalid reference to a type variable `typeRef` that was found in `span`"""
            typeRefName = s"`{typeRef}`"

            ownerName =
                if sd.isType: s"type `{sd.name.show}`"
                else if sd.owner.isConstructor: s"the constructor of `{sd.owner.owner.name.show}`"
                else: s"method `{sd.owner.name.show}`"

            msg = InvalidReferenceInImplicitNotFoundAnnotation(typeRefName, ownerName)
            startPos = span.shift(variableOffsetinArgumentLiteral + 1).startPos  # +1 because of 0-based index
            pos = ctx.source.atSpan(startPos)
            report.warning(msg, pos)

        private def forEachTypeVariableReferenceIn(s: String)(f: (String, Int) => Unit) =
            " Calls the supplied function for each quoted reference to a type variable in <pre>s</pre>.\n The input\n\n ```scala\n    \"This is a ${T}ype re${F}erence\"\n //  ^0          ^12       ^22\n ```\n\n will lead to two invocations of `f`, once with `(T, 12)` and once with `(F, 22)` as argument.\n\n@param s The string to query for type variable references.\n@param f A function to apply to every pair of (\\<type variable>, \\<position in string>)."
            # matches quoted references such as "${A}", "${ Abc }", etc.
            referencePattern = "\\$\\{\\s*([^}\\s]+)\\s*\\}".r
            matches = referencePattern.findAllIn(s)
            for reference in matches:
                referenceOffset = matches.start
                prefixlessReference = reference.replaceFirst("\\$\\{\\s*", "")
                variableOffset = referenceOffset + reference.length - prefixlessReference.length
                variableName = prefixlessReference.replaceFirst("\\s*\\}", "")
                f(variableName, variableOffset)
    end checkImplicitNotFoundAnnotation

    def checkAnyRefMethodCall(tree: Tree)(using Context): Unit =
        extension (c: Context):
            def enclosingClass: Symbol =
                c.outersIterator.find(_.isClassDefContext).map(_.owner).getOrElse(NoSymbol)

        sym = tree.symbol
        if sym.exists and defn.topClasses.contains(sym.owner):
            match tree.tpe:
            case (tp: NamedType) if tp.prefix.typeSymbol != ctx.enclosingClass:
                report.warning(UnqualifiedCallToAnyRefMethod(tree, sym), tree)
            case _: ()

    private def createAddMissingMethodsAction(clazz: ClassSymbol, methods: List[String])(using Context): List[CodeAction] =
        # Synthetic classes (e.g. anonymous classes generated by macros) may have
        # no corresponding node in the untyped AST. In that case there's nothing
        # to anchor a source-level patch to, so we don't offer the action.
        match NavigateAST.untypedPath(clazz.span):
        case (untypedTree: untpd.Tree) :: _: addMissingMethodsActionPatch(clazz, methods, untypedTree)
        case _: Nil

    private def createMakeClassAbstractAction(clazz: ClassSymbol)(using Context): List[CodeAction] =
        """ Code action that prepends the `abstract` modifier to the class declaration.

            Only offered for regular classes that can legally become abstract. We skip:
              - modules (`object`s are implicitly final),
              - anonymous classes (no source-level keyword to modify),
              - case classes (cannot be abstract),
              - already-final classes (mutually exclusive with abstract),
              - synthetic classes (enum case singletons, given bodies, etc.).

            As with [[createAddMissingMethodsAction]], if the class has no node in
            the untyped AST (e.g. macro-generated) we skip silently.
        """
        from .dotty.tools.dotc.rewrites.Rewrites import ActionPatch

        ineligible =
            clazz.`is`(Module) or clazz.isAnonymousClass or clazz.`is`(Case) or clazz.`is`(Final)
            or clazz.`is`(Synthetic)

        if ineligible: Nil
        else:
            match NavigateAST.untypedPath(clazz.span):
            case (untypedTree: untpd.Tree) :: _:
                insertPos = untypedTree.sourcePos.withSpan(Span(untypedTree.span.start))
                patch = ActionPatch(insertPos, "abstract ")
                List(CodeAction(s"Make `{clazz.name.show}` abstract", `None`, List(patch)))
            case _: Nil

    private def addMissingMethodsActionPatch(clazz: ClassSymbol, methods: List[String], untypedTree: untpd.Tree)(using Context): List[CodeAction] =
        from .dotty.tools.dotc.rewrites.Rewrites import ActionPatch
        classSrcPos = clazz.srcPos
        content = classSrcPos.sourcePos.source.textContent()
        span = classSrcPos.endPos.span
        classText = content.substring(untypedTree.span.start, untypedTree.span.end)
        classHasBraces = classText.contains("{") and classText.contains("}")
        # Indentation for inserted methods
        lineStart = content.lastIndexWhere(isLineBreakChar, end = span.end - 1) + 1

        baseIndent =
            content.toSeq.slice(lineStart, span.end).takeWhile(c => c == c' ' or c == c'\t').mkString

        indent = baseIndent + "  "
        formattedMethods = methods.map(m => s"{indent}{m}").mkString("\n")

        isBracelessSyntax =
            match untypedTree:
            case untpd.TypeDef(_, tmpl: untpd.Template): not classText.contains("{") and tmpl.body.nonEmpty
            case _: False

        if (classHasBraces):
            insertBeforeBrace = untypedTree.sourcePos.withSpan(Span(untypedTree.span.end - 1))
            braceStart = classText.indexOf(c'{{')
            braceEnd = classText.lastIndexOf(c'}}')
            bodyBetweenBraces = classText.slice(braceStart + 1, braceEnd)
            bodyIsEmpty = bodyBetweenBraces.forall(_.isWhitespace)
            bodyContainsNewLine = bodyBetweenBraces.exists(isLineBreakChar)
            prefix = if (bodyContainsNewLine): "" else: "\n"
            patchText = prefix + formattedMethods + "\n"
            patch = ActionPatch(insertBeforeBrace, patchText)
            List(CodeAction("Add missing methods", `None`, List(patch)))
        else if (isBracelessSyntax):
            insertAfterLastDef =
                match untypedTree:
                case untpd.TypeDef(_, tmpl: untpd.Template) if tmpl.body.nonEmpty:
                    lastDef = tmpl.body.last
                    lastDef.sourcePos.withSpan(Span(lastDef.span.end))
                case _: untypedTree.sourcePos.withSpan(Span(untypedTree.span.end))

            patchText = "\n" + formattedMethods
            patch = ActionPatch(insertAfterLastDef, patchText)
            List(CodeAction("Add missing methods", `None`, List(patch)))
        else:
            # Class has no body – add whole `{ ... }` after class header, same line
            insertAfterHeader = untypedTree.sourcePos.withSpan(Span(untypedTree.span.end))
            patchText = " {\n" + formattedMethods + "\n" + "}"
            patch = ActionPatch(insertAfterHeader, patchText)
            List(CodeAction("Add missing methods", `None`, List(patch)))

from .RefChecks import *

open class RefChecks extends MiniPhase:
    """ Post-attribution checking and transformation, which fulfills the following roles

        1. This phase performs the following checks.

        - only one overloaded alternative defines default arguments
        - applyDynamic methods are not overloaded
        - all overrides conform to rules laid down by `checkAllOverrides`.
        - any value classes conform to rules laid down by `checkDerivedValueClass`.
        - this(...) constructor calls do not forward reference other definitions in their block (not even lazy vals).
        - no forward reference in a local block jumps over a non-lazy val definition.
        - a class and its companion object do not both define a class or module with the same name.

        2. It warns about references to symbols labeled deprecated or migration.

        3. It eliminates macro definitions.

        4. It makes members not private where necessary. The following members
        cannot be private in the Java model:
         - term members of traits
         - the primary constructor of a value class
         - the parameter accessor of a value class
         - members accessed from an inner or companion class.
        All these members are marked as NotJavaPrivate.
        Unlike in Scala 2.x not-private members keep their name. It is
        up to the backend to find a unique expanded name for them. The
        rationale to do name changes that late is that they are very fragile.

        todo: But RefChecks is not done yet. It's still a somewhat dirty port from the Scala 2 version.
        todo: move untrivial logic to their own mini-phases
    """
    private val thisPhase: {self} = self
    from .tpd import *
    override open def phaseName: String = RefChecks.name
    override open def description: String = RefChecks.description
    override open def runsAfter: Set[String] = Set(ElimRepeated.name)

    # Needs to run after ElimRepeated for override checks involving varargs methods

    override open def transformValDef(tree: ValDef)(using Context): ValDef =
        sym = tree.symbol
        if sym.exists:
            checkNoPrivateOverrides(sym)
            checkVolatile(sym)
            checkPublicFlexibleTypes(sym)
            if (sym.exists and sym.owner.isTerm):
                match tree.rhs:
                case Ident(nme.WILDCARD): report.error(UnboundPlaceholderParameter(), sym.srcPos)
                case _: ()
        tree

    override open def transformDefDef(tree: DefDef)(using Context): DefDef =
        sym = tree.symbol
        checkNoPrivateOverrides(sym)
        checkImplicitNotFoundAnnotation.defDef(sym.denot)
        checkUnaryMethods(sym)
        checkExtensionMethods(sym)
        checkPublicFlexibleTypes(sym)
        tree

    override open def transformTypeDef(tree: TypeDef)(using Context): {tree} =
        if tree.isClassDef:
            sym = tree.symbol
            owner = sym.owner
            if sym.`is`(Override) and owner.`is`(Package): report.error(OverridesNothing(sym), sym.srcPos)
        tree

    override open def transformTemplate(tree: Template)(using Context): Tree =
        try:
            cls = ctx.owner.asClass
            checkOverloadedRestrictions(cls)
            checkParents(cls, tree.parents)
            if (cls.`is`(Trait)): tree.parents.foreach(checkParentPrefix(cls, _))
            checkCompanionNameClashes(cls)
            checkAllOverrides(cls)
            checkImplicitNotFoundAnnotation.template(cls.classDenot)
            tree
        except TypeError as ex:
            report.error(ex, tree.srcPos)
            tree

    override open def transformIdent(tree: Ident)(using Context): Tree =
        checkAnyRefMethodCall(tree)
        tree

    override open def transformSelect(tree: tpd.Select)(using Context): tpd.Tree =
        def shouldNotBeSynchronized(sym: Symbol): Boolean =
            sym.unforcedAnnotation(defn.JdkInternalValueBasedAnnot).nonEmpty or sym == defn.BoxedUnitClass
        # other boxed classes have the annotation; this one is defined by the Scala stdlib

        if tree.name == nme.synchronized_ and shouldNotBeSynchronized(tree.qualifier.tpe.stripNull().typeSymbol):
            report.warning(SynchronizedCallOnValueClass(tree), tree.srcPos)
        tree
