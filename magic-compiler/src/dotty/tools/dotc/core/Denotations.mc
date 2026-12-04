# package dotty.tools
# package dotc
# package core
from .TypeErrors import MissingType, TypeError
from .SymDenotations import SymDenotation, ClassDenotation, NoDenotation, LazyType, stillValid, acceptStale, traceInvalid
from .Contexts import *
from .Names import *
from .NameKinds import *
from .StdNames import *
from .Symbols import NoSymbol
from .Symbols import *
from .Types import *
from .Periods import *
from .Phases import DenotTransformerInfo
from .Flags import *
from .DenotTransformers import *
from .Decorators import *
from .Signature.MatchDegree import *
from .printing.Texts import *
from .printing import Printer
from .io import AbstractFile
from .config import Config
from .config.Printers import overload
from .util.common import *
from .typer.ProtoTypes import NoViewsAllowed
from .reporting import Message
from .collection.mutable import ListBuffer
from scala.compiletime import uninitialized

object Denotations:
    """ Denotations represent the meaning of symbols and named types.
        The following diagram shows how the principal types of denotations
        and their denoting entities relate to each other. Lines ending in
        a down-arrow `v` are member methods. The two methods shown in the diagram are
        "symbol" and "deref". Both methods are parameterized by the current context,
        and are effectively indexed by current period.

        Lines ending in a horizontal line mean subtyping (right is a subtype of left).

        NamedType
          |                                          Symbol---------ClassSymbol
          |                                            |                |
          | denot                                      | denot          | denot
          v                                            v                v
        Denotation-+-----SingleDenotation-+------SymDenotation-+----ClassDenotation
                   |                      |
                   +-----MultiDenotation  |
                                          |
                                          +--UniqueRefDenotation
                                          +--JointRefDenotation

        Here's a short summary of the classes in this diagram.

        NamedType                A type consisting of a prefix type and a name, with fields
                                    prefix: Type
                                    name: Name
                                 It has two subtypes: TermRef and TypeRef
        Symbol                   A label for a definition or declaration in one compiler run
        ClassSymbol              A symbol representing a class
        Denotation               The meaning of a named type or symbol during a period
        MultiDenotation          A denotation representing several overloaded members
        SingleDenotation         A denotation representing a non-overloaded member or definition, with main fields
                                    symbol: Symbol
                                    info: Type
        UniqueRefDenotation      A denotation referring to a single definition with some member type
        JointRefDenotation       A denotation referring to a member that could resolve to several definitions
        SymDenotation            A denotation representing a single definition with its original type, with main fields
                                    name: Name
                                    owner: Symbol
                                    flags: Flags
                                    privateWithin: Symbol
                                    annotations: List[Annotation]
        ClassDenotation          A denotation representing a single class definition.
    """
    witness def eqDenotation: CanEqual[Denotation, Denotation] = CanEqual.derived

    abstract class PreDenotation:
        """ A PreDenotation represents a group of single denotations or a single multi-denotation
            It is used as an optimization to avoid forming MultiDenotations too eagerly.
        """
        def exists: Boolean
        """ A denotation in the group exists"""

        def first: Denotation
        """ First/last denotation in the group"""

        def last: Denotation

        def toDenot(pre: Type)(using Context): Denotation
        """ Convert to full denotation by &-ing all elements"""

        def containsSym(sym: Symbol): Boolean
        """ Group contains a denotation that refers to given symbol"""

        def matches(other: SingleDenotation)(using Context): Boolean
        """ Group contains a denotation with the same signature as `other`"""

        def filterWithPredicate(p: SingleDenotation => Boolean): PreDenotation
        """ Keep only those denotations in this group which satisfy predicate `p`."""

        def filterDisjoint(denots: PreDenotation)(using Context): PreDenotation
        """ Keep only those denotations in this group which have a signature
            that's not already defined by `denots`.
        """

        def mapInherited(ownDenots: PreDenotation, prevDenots: PreDenotation, pre: Type)(using Context): PreDenotation
        """ Keep only those inherited members M of this predenotation for which the following is true
             - M is not marked Private
             - If M has a unique symbol, it does not appear in `prevDenots`.
             - M's signature as seen from prefix `pre` does not appear in `ownDenots`
            Return the denotation as seen from `pre`.
            Called from SymDenotations.computeMember. There, `ownDenots` are the denotations found in
            the base class, which shadow any inherited denotations with the same signature.
            `prevDenots` are the denotations that are defined in the class or inherited from
            a base type which comes earlier in the linearization.
        """

        def filterWithFlags(required: FlagSet, excluded: FlagSet)(using Context): PreDenotation
        """ Keep only those denotations in this group that have all of the flags in `required`,
            but none of the flags in `excluded`.
        """

        def aggregate[T](f: SingleDenotation => T, g: (T, T) => T): T
        """ Map `f` over all single denotations and aggregate the results with `g`."""

        private var cachedPrefix: Type := uninitialized
        private var cachedAsSeenFrom: AsSeenFromResult := uninitialized
        private var validAsSeenFrom: Period := Nowhere
        type AsSeenFromResult <: PreDenotation

        open def asSeenFrom(pre: Type)(using Context): AsSeenFromResult =
            """ The denotation with info(s) as seen from prefix type"""
            if (Config.cacheAsSeenFrom):
                if ((cachedPrefix `ne` pre) or ctx.period != validAsSeenFrom):
                    cachedAsSeenFrom := computeAsSeenFrom(pre)
                    cachedPrefix := pre
                    validAsSeenFrom := if (pre.isProvisional): Nowhere else: ctx.period
                cachedAsSeenFrom
            else: computeAsSeenFrom(pre)

        #[protected]# def computeAsSeenFrom(pre: Type)(using Context): AsSeenFromResult

        open def union(that: PreDenotation): PreDenotation =
            """ The union of two groups."""
            if (not self.exists): that
            else if (not that.exists): self
            else: DenotUnion(self, that)

    abstract into class Denotation(open val symbol: Symbol, #[protected]# var myInfo: Type, open val isType: Boolean) extends PreDenotation, printing.Showable:
        """ A denotation is the result of resolving
            a name (either simple identifier or select) during a given period.

            Denotations can be combined with `&` and `|`.
            & is conjunction, | is disjunction.

            `&` will create an overloaded denotation from two
            non-overloaded denotations if their signatures differ.
            Analogously `|` of two denotations with different signatures will give
            an empty denotation `NoDenotation`.

            A denotation might refer to `NoSymbol`. This is the case if the denotation
            was produced from a disjunction of two denotations with different symbols
            and there was no common symbol in a superclass that could substitute for
            both symbols. Here is an example:

            Say, we have:

              class A { def f: A }
              class B { def f: B }
              val x: A | B = if (test) new A else new B
              val y = x.f

            Then the denotation of `y` is `SingleDenotation(NoSymbol, A | B)`.

            @param symbol  The referencing symbol, or NoSymbol is none exists
        """
        type AsSeenFromResult <: Denotation

        def info(using Context): Type =
            """ The type info.
                The info is an instance of TypeType iff this is a type denotation
                Uncompleted denotations set myInfo to a LazyType.
            """
            def completeInfo =  # Written this way so that `info` is small enough to be inlined
                self.asInstanceOf[SymDenotation].completeFrom(myInfo.asInstanceOf[LazyType])
                info

            if (myInfo.isInstanceOf[LazyType]): completeInfo else: myInfo

        def infoOrCompleter: Type
        """ The type info, or, if this is a SymDenotation where the symbol
            is not yet completed, the completer
        """

        open def isTerm: Boolean = not isType
        """ Is this a reference to a term symbol?"""

        def isOverloaded: Boolean = isInstanceOf[MultiDenotation]
        """ Is this denotation overloaded?"""

        def hasUniqueSym: Boolean
        """ Denotation points to unique symbol; false for overloaded denotations
           and JointRef denotations.
        """

        def name(using Context): Name
        """ The name of the denotation"""

        def signature(using Context): Signature
        """ The signature of the denotation."""

        def atSignature(sig: Signature, targetName: Name, site: Type = NoPrefix, relaxed: Boolean = False)(using Context): Denotation
        """ Resolve overloaded denotation to pick the ones with the given signature
            when seen from prefix `site`.
            @param relaxed  When true, consider only parameter signatures for a match.
        """

        def current(using Context): Denotation
        """ The variant of this denotation that's current in the given context.
            If no such denotation exists, returns the denotation with each alternative
            at its first point of definition.
        """

        private var myValidFor: Period := Nowhere
        """ The period during which this denotation is valid."""

        def validFor: Period = myValidFor

        def validFor_=(p: Period): Unit =
            myValidFor := p
            symbol.invalidateDenotCache()

        open def exists: Boolean = True
        """ Is this denotation different from NoDenotation or an ErrorDenotation?"""

        def mapInfo(f: Type => Type)(using Context): Denotation
        """ A denotation with the info of this denotation transformed using `f`"""

        inline def orElse(inline that: Denotation): Denotation = if (self.exists): self else: that
        """ If this denotation does not exist, fallback to alternative"""

        def alternatives: List[SingleDenotation] = altsWith(alwaysTrue)
        """ The set of alternative single-denotations making up this denotation"""

        def altsWith(p: Symbol => Boolean): List[SingleDenotation]
        """ The alternatives of this denotation that satisfy the predicate `p`."""

        def suchThat(p: Symbol => Boolean)(using Context): SingleDenotation
        """ The unique alternative of this denotation that satisfies the predicate `p`,
            or NoDenotation if no satisfying alternative exists.
            @throws TypeError if there is at more than one alternative that satisfies `p`.
        """

        override def filterWithPredicate(p: SingleDenotation => Boolean): Denotation

        open def checkUnique(using Context): SingleDenotation = suchThat(alwaysTrue)
        """ If this is a SingleDenotation, return it, otherwise throw a TypeError"""

        def hasAltWith(p: SingleDenotation => Boolean): Boolean
        """ Does this denotation have an alternative that satisfies the predicate `p`?"""

        inline def hasAltWithInline(inline p: SingleDenotation => Boolean): Boolean =
            inline match self:
            case (mbr: SingleDenotation): mbr.exists and p(mbr)
            case mbr: mbr.hasAltWith(p)

        def accessibleFrom(pre: Type, superAccess: Boolean = False)(using Context): Denotation
        """ The denotation made up from the alternatives of this denotation that
            are accessible from prefix `pre`, or NoDenotation if no accessible alternative exists.
        """

        open def isDefinedInCurrentUnit(using Context): Boolean =
            """ Is (some alternative of) the given denotation `denot` defined in current compilation unit?"""
            match self:
            case MultiDenotation(d1, d2): d1.isDefinedInCurrentUnit or d2.isDefinedInCurrentUnit
            case (denot: SingleDenotation):
                (ctx.compilationUnit `ne` NoCompilationUnit) and denot.symbol.source == ctx.compilationUnit.source

        open def findMember(name: Name, pre: Type, required: FlagSet, excluded: FlagSet)(using Context): Denotation =
            """ Find member of this denotation with given `name`, all `required`
                flags and no `excluded` flag, and produce a denotation that contains the type of the member
                as seen from given prefix `pre`.
            """
            info.findMember(name, pre, required, excluded)

        inline def disambiguate(inline p: Symbol => Boolean)(using Context): SingleDenotation =
            """ If this denotation is overloaded, filter with given predicate.
                If result is still overloaded throw a TypeError.
                Note: disambiguate is slightly different from suchThat in that
                single-denotations that do not satisfy the predicate are left alone
                (whereas suchThat would map them to NoDenotation).
            """
            match self:
            case (sdenot: SingleDenotation): sdenot
            case mdenot: suchThat(p) `orElse` NoQualifyingRef(alternatives)

        open def requiredSymbol(kind: String, name: Name, site: Denotation = NoDenotation, args: List[Type] = Nil, generateStubs: Boolean = True)(p: Symbol => Boolean)(using Context): Symbol =
            """ Return symbol in this denotation that satisfies the given predicate.
                if generateStubs is specified, return a stubsymbol if denotation is a missing ref.
                Throw a `TypeError` if predicate fails to disambiguate symbol or no alternative matches.
            """
            match disambiguate(p):
            case MissingRef(ownerd, name) as m if generateStubs:
                if ctx.settings.YdebugMissingRefs.value: m.ex.printStackTrace()
                newStubSymbol(ownerd.symbol, name)
            case NoDenotation | (_: NoQualifyingRef) | (_: MissingRef):
                def argStr = if (args.isEmpty): "" else: i" matching ({args}%, %)"

                msg =
                    if site.exists: em"{site} does not have a member {kind} {name}{argStr}"
                    else: em"missing: {kind} {name}{argStr}"

                raise TypeError(msg)
            case denot: denot.symbol

        open def requiredMethod(pname: PreName)(using Context): TermSymbol =
            name = pname.toTermName
            info.member(name).requiredSymbol("method", name, self)(_.`is`(Method)).asTerm

        open def requiredMethodRef(name: PreName)(using Context): TermRef = requiredMethod(name).termRef

        open def requiredMethod(pname: PreName, argTypes: List[Type])(using Context): TermSymbol =
            name = pname.toTermName
            info.member(name).requiredSymbol("method", name, self, argTypes): x =>
                x.`is`(Method) and:
                    match x.info.paramInfoss:
                    case paramInfos :: Nil: paramInfos.corresponds(argTypes)(_ =:= _)
                    case _: False
            .asTerm

        open def requiredMethodRef(name: PreName, argTypes: List[Type])(using Context): TermRef =
            requiredMethod(name, argTypes).termRef

        open def requiredValue(pname: PreName)(using Context): TermSymbol =
            name = pname.toTermName
            info.member(name).requiredSymbol("field or getter", name, self)(_.info.isParameterless).asTerm

        open def requiredValueRef(name: PreName)(using Context): TermRef = requiredValue(name).termRef

        open def requiredClass(pname: PreName)(using Context): ClassSymbol =
            name = pname.toTypeName
            info.member(name).requiredSymbol("class", name, self)(_.isClass).asClass

        open def requiredType(pname: PreName)(using Context): TypeSymbol =
            name = pname.toTypeName
            info.member(name).requiredSymbol("type", name, self)(_.isType).asType

        open def matchingDenotation(site: Type, targetType: Type, targetName: Name)(using Context): SingleDenotation =
            """ The alternative of this denotation that has a type matching `targetType` when seen
                as a member of type `site` and that has a target name matching `targetName`, or
                `NoDenotation` if none exists.
            """
            def qualifies(sym: Symbol) =
                site.memberInfo(sym).matchesLoosely(targetType) and sym.hasTargetName(targetName)

            if (isOverloaded):
                match atSignature(targetType.signature, targetName, site, relaxed = True):
                case (sd: SingleDenotation): sd.matchingDenotation(site, targetType, targetName)
                case md: md.suchThat(qualifies(_))
            else if (exists and not qualifies(symbol)): NoDenotation
            else: asSingleDenotation

        open def meet(that: Denotation, pre: Type, safeIntersection: Boolean = False)(using Context): Denotation =
            """ Form a denotation by conjoining with denotation `that`.

                NoDenotations are dropped. MultiDenotations are handled by merging
                parts with same signatures. SingleDenotations with equal signatures
                are joined by following this sequence of steps:

                1. If exactly one the denotations has an inaccessible symbol, pick the other one.
                2. Otherwise, if one of the infos overrides the other one, and the associated
                   symbol does not score strictly lower than the other one,
                   pick the associated denotation.
                3. Otherwise, if the two infos can be combined with `infoMeet`, pick that as
                   result info, and pick the symbol that scores higher as result symbol,
                   or pick `sym1` as a tie breaker. The picked info and symbol are combined
                   in a JointDenotation.
                4. Otherwise, if one of the two symbols scores strongly higher than the
                   other one, pick the associated denotation.
                5. Otherwise return a multi-denotation consisting of both denotations.

                Symbol scoring is determined according to the following ranking
                where earlier criteria trump later ones. Cases marked with (*)
                give a strong score advantage, the others a weak one.

                1. The symbol exists, and the other one does not. (*)
                2. The symbol is not a bridge, but the other one is. (*)
                3. The symbol is concrete, and the other one is deferred
                4. The symbol appears before the other in the linearization of `pre`
                5. The symbol's visibility is strictly greater than the other one's.
                6. The symbol is a method, but the other one is not.
            """
            def mergeDenot(denot1: Denotation, denot2: SingleDenotation): Denotation =
                """ Try to merge denot1 and denot2 without adding a new signature."""
                match denot1:
                case MultiDenotation(denot11, denot12) as denot1:
                    d1 = mergeDenot(denot11, denot2)
                    if (d1.exists): denot1.derivedUnionDenotation(d1, denot12)
                    else:
                        d2 = mergeDenot(denot12, denot2)
                        if (d2.exists): denot1.derivedUnionDenotation(denot11, d2) else: NoDenotation
                case (denot1: SingleDenotation):
                    if (denot1 `eq` denot2): denot1
                    else if denot1.matches(denot2): mergeSingleDenot(denot1, denot2)
                    else: NoDenotation

            def mergeSingleDenot(denot1: SingleDenotation, denot2: SingleDenotation): Denotation =
                """ Try to merge single-denotations."""
                info1 = denot1.info
                info2 = denot2.info
                sym1 = denot1.symbol
                sym2 = denot2.symbol

                def linearScore(owner1: Symbol, owner2: Symbol): Int =
                    """ Does `owner1` come before `owner2` in the linearization of `pre`?"""
                    def searchBaseClasses(bcs: List[ClassSymbol]): Int =
                        match bcs:
                        case bc :: bcs1:
                            if bc `eq` owner1: 1
                            else if bc `eq` owner2: -1
                            else: searchBaseClasses(bcs1)
                        case Nil: 0

                    if owner1 `eq` owner2: 0
                    else if owner1.derivesFrom(owner2): 1
                    else if owner2.derivesFrom(owner1): -1
                    else: searchBaseClasses(pre.baseClasses)
                end linearScore

                def accessBoundary(sym: Symbol) =
                    """ Similar to SymDenotation#accessBoundary, but without the special cases."""
                    if (sym.`is`(Private)): sym.owner
                    else:
                        sym.privateWithin.orElse:
                            if (sym.`is`(Protected)): sym.owner.enclosingPackageClass else: defn.RootClass

                def isHidden(sym: Symbol) = sym.exists and not sym.isAccessibleFrom(pre)
                # In typer phase filter out denotations with symbols that are not
                # accessible. After typer, this is not possible since we cannot guarantee
                # that the current owner is set correctly. See pos/14660.scala.
                hidden1 = isHidden(sym1) and ctx.isTyper
                hidden2 = isHidden(sym2) and ctx.isTyper
                if hidden1 and not hidden2: denot2
                else if hidden2 and not hidden1: denot1
                else:
                    # The score that determines which symbol to pick for the result denotation.
                    # A value > 0 means pick `sym1`, < 0 means pick `sym2`.
                    # A value of +/- 2 means pick one of the denotations as a tie-breaker
                    # if a common info does not exist.
                    val symScore: Int =
                        if not sym1.exists: -2
                        else if not sym2.exists: 2
                        else if sym1.`is`(Bridge) and not sym2.`is`(Bridge): -2
                        else if sym2.`is`(Bridge) and not sym1.`is`(Bridge): 2
                        else if not sym1.isAsConcrete(sym2): -1
                        else if not sym2.isAsConcrete(sym1): 1
                        else:
                            linScore = linearScore(sym1.owner, sym2.owner)
                            if linScore != 0: linScore
                            else:
                                boundary1 = accessBoundary(sym1)
                                boundary2 = accessBoundary(sym2)
                                if boundary1.isProperlyContainedIn(boundary2): -1
                                else if boundary2.isProperlyContainedIn(boundary1): 1
                                else if sym2.`is`(Method) and not sym1.`is`(Method): -1
                                else if sym1.`is`(Method) and not sym2.`is`(Method): 1
                                else: 0

                    matchLoosely = sym1.matchNullaryLoosely or sym2.matchNullaryLoosely

                    compareCtx =
                        if sym1.`is`(JavaDefined) and sym2.`is`(JavaDefined):
                            ctx.withProperty(TypeComparer.ComparingJavaMethods, Some(()))
                        else: ctx

                    if symScore <= 0 and info2.overrides(info1, matchLoosely, checkClassInfo = False)(using compareCtx):
                        denot2
                    else if symScore >= 0 and info1.overrides(info2, matchLoosely, checkClassInfo = False)(using compareCtx):
                        denot1
                    else:
                        jointInfo = infoMeet(info1, info2, safeIntersection)
                        if jointInfo.exists:
                            sym = if symScore >= 0: sym1 else: sym2
                            JointRefDenotation(
                                sym,
                                jointInfo,
                                denot1.validFor & denot2.validFor,
                                pre,
                                denot1.isRefinedMethod or denot2.isRefinedMethod
                            )
                        else if symScore == 2: denot1
                        else if symScore == -2: denot2
                        else:
                            overload.println:
                                i"overloaded with same signature: {sym1.showLocated}: {info1} / {sym2.showLocated}: {info2}, info = {info1.getClass}, {info2.getClass}, {jointInfo}"
                            MultiDenotation(denot1, denot2)
            end mergeSingleDenot

            if (self `eq` that): self
            else if (not self.exists): that
            else if (not that.exists): self
            else:
                match that:
                case (that: SingleDenotation):
                    r = mergeDenot(self, that)
                    if (r.exists): r else: MultiDenotation(self, that)
                case MultiDenotation(denot1, denot2) as that: self.meet(denot1, pre).meet(denot2, pre)

        def asSingleDenotation: SingleDenotation = asInstanceOf[SingleDenotation]
        def asSymDenotation: SymDenotation = asInstanceOf[SymDenotation]
        open def toText(printer: Printer): Text = printer.toText(self)
        # ------ PreDenotation ops ----------------------------------------------

        def toDenot(pre: Type)(using Context): Denotation = self
        def containsSym(sym: Symbol): Boolean = hasUniqueSym and (symbol `eq` sym)

    # ------ Info meets ----------------------------------------------------

    private def mergeParamNames(tp1: LambdaType, tp2: LambdaType): List[tp1.ThisName] =
        """ Merge parameter names of lambda types. If names in corresponding positions match, keep them,
            otherwise generate new synthetic names.
        """
        ([if (name1 == name2): name1 else: tp1.companion.syntheticParamName(idx) for (name1, name2, idx) in tp1.paramNames.lazyZip(tp2.paramNames).lazyZip(tp1.paramNames.indices)]).toList

    def infoMeet(tp1: Type, tp2: Type, safeIntersection: Boolean)(using Context): Type =
        """ Normally, `tp1 & tp2`, with extra care taken to return `tp1` or `tp2` directly if that's
            a valid answer. Special cases for matching methods and classes, with
            the possibility of returning NoType. Special handling of ExprTypes, where mixed
            intersections widen the ExprType away.
        """
        if tp1 `eq` tp2: tp1
        else:
            match tp1:
            case (tp1: TypeBounds):
                match tp2:
                case (tp2: TypeBounds): if safeIntersection: tp1 `safe_&` tp2 else: tp1 & tp2
                case (tp2: ClassInfo): tp2
                case _: NoType
            case (tp1: ClassInfo):
                match tp2:
                case (tp2: ClassInfo) if tp1.cls `eq` tp2.cls: tp1.derivedClassInfo(tp1.prefix & tp2.prefix)
                case (tp2: TypeBounds): tp1
                case _: NoType
            case (tp1: MethodType):
                match tp2:
                case (tp2: MethodType) if TypeComparer.matchingMethodParams(tp1, tp2) and tp1.isImplicitMethod == tp2.isImplicitMethod:
                    resType = infoMeet(tp1.resType, tp2.resType.subst(tp2, tp1), safeIntersection)
                    if resType.exists: tp1.derivedLambdaType(mergeParamNames(tp1, tp2), tp1.paramInfos, resType)
                    else: NoType
                case _: NoType
            case (tp1: PolyType):
                match tp2:
                case (tp2: PolyType) if tp1.paramNames.hasSameLengthAs(tp2.paramNames):
                    resType = infoMeet(tp1.resType, tp2.resType.subst(tp2, tp1), safeIntersection)
                    if resType.exists:
                        tp1.derivedLambdaType(
                            mergeParamNames(tp1, tp2),
                            tp1.paramInfos.zipWithConserve(tp2.paramInfos)(_ & _),
                            resType
                        )
                    else: NoType
                case _: NoType
            case ExprType(rtp1):
                match tp2:
                case ExprType(rtp2): ExprType(rtp1 & rtp2)
                case _: infoMeet(rtp1, tp2, safeIntersection)
            case _:
                match tp2:
                case (_: MethodType) | (_: PolyType): NoType
                case _: tp1 & tp2.widenExpr
    end infoMeet

    abstract into class SingleDenotation(symbol: Symbol, initInfo: Type, isType: Boolean) extends Denotation(symbol, initInfo, isType):
        """ A non-overloaded denotation"""
        #[protected]# def newLikeThis(symbol: Symbol, info: Type, pre: Type, isRefinedMethod: Boolean)(using Context): SingleDenotation
        def name(using Context): Name = symbol.name

        open def prefix: Type = NoPrefix
        """ For SymDenotation, this is NoPrefix. For other denotations this is the prefix
            under which the denotation was constructed.

            Note that `asSeenFrom` might return a `SymDenotation` and therefore in
            general one cannot rely on `prefix` being set, see
            `Config.reuseSymDenotations` for details.
        """

        open def isRefinedMethod: Boolean = False
        """ True if the info of this denotation comes from a refinement."""

        def signature(using Context): Signature =
            """ For SymDenotations, the language-specific signature of the info, depending on
                where the symbol is defined. For non-SymDenotations, the Scala 3
                signature.

                Invariants:
                - Before erasure, the signature of a denotation is always equal to the
                  signature of its corresponding initial denotation.
                - Two distinct overloads will have SymDenotations with distinct
                  signatures (the SELECTin tag in Tasty relies on this to refer to an
                  overload unambiguously). Note that this only applies to
                  SymDenotations, in general we cannot assume that distinct
                  SingleDenotations will have distinct signatures (cf #9050).
            """
            signature(sourceLanguage =
                if isType or not self.isInstanceOf[SymDenotation]: SourceLanguage.Scala3
                else: SourceLanguage(symbol))

        open def signature(sourceLanguage: SourceLanguage)(using Context): Signature =  # don't force info if this is a type denotation
            """ Overload of `signature` which lets the caller pick the language used
                to compute the signature of the info. Useful to match denotations defined in
                different classes (see `matchesLoosely`).
            """
            if (isType): Signature.NotAMethod
            else:
                match info:
                case (info: MethodOrPoly):
                    try: info.signature(sourceLanguage)
                    except Exception as ex:
                        if ctx.debug: report.echo(s"cannot take signature of {info}")
                        raise ex
                case _: Signature.NotAMethod

        open def derivedSingleDenotation(symbol: Symbol, info: Type, pre: Type = self.prefix, isRefinedMethod: Boolean = self.isRefinedMethod)(using Context): SingleDenotation =
            if ((symbol `eq` self.symbol) and (info `eq` self.info) and (pre `eq` self.prefix) and (isRefinedMethod == self.isRefinedMethod)):
                self
            else: newLikeThis(symbol, info, pre, isRefinedMethod)

        open def mapInfo(f: Type => Type)(using Context): SingleDenotation =
            derivedSingleDenotation(symbol, f(info))

        inline def orElse(inline that: SingleDenotation): SingleDenotation =
            if (self.exists): self else: that

        open def altsWith(p: Symbol => Boolean): List[SingleDenotation] =
            if (exists and p(symbol)): self :: Nil else: Nil

        open def suchThat(p: Symbol => Boolean)(using Context): SingleDenotation =
            if (exists and p(symbol)): self else: NoDenotation

        open def hasAltWith(p: SingleDenotation => Boolean): Boolean = exists and p(self)

        open def accessibleFrom(pre: Type, superAccess: Boolean)(using Context): Denotation =
            if (not symbol.exists or symbol.isAccessibleFrom(pre, superAccess)): self else: NoDenotation

        open def atSignature(sig: Signature, targetName: Name, site: Type, relaxed: Boolean)(using Context): SingleDenotation =
            situated = if site == NoPrefix: self else: asSeenFrom(site)

            sigMatches =
                try:
                    match sig.matchDegree(situated.signature):
                    case FullMatch: True
                    case MethodNotAMethodMatch:
                        # See comment in `matches`
                        relaxed and not symbol.`is`(JavaDefined)
                    case ParamMatch: relaxed
                    case noMatch: False
                except MissingType as ex: False

            if sigMatches and symbol.hasTargetName(targetName): self else: NoDenotation

        open def matchesImportBound(bound: Type)(using Context): Boolean =
            if bound.isRef(defn.NothingClass): False
            else if bound.isAny: True
            else: NoViewsAllowed.normalizedCompatible(info, bound, keepConstraint = False)

        # ------ Transformations -----------------------------------------

        #[protected]# var nextInRun: SingleDenotation := self
        """ The next SingleDenotation in this run, with wrap-around from last to first.

            There may be several `SingleDenotation`s with different validity
            representing the same underlying definition at different phases.
            These are called a "flock". Flock members are generated by
            `current`. Flock members are connected in a ring
            with their `nextInRun` fields.

            There are the following invariants concerning flock members

            1) validity periods are non-overlapping
            2) the union of all validity periods is a contiguous
               interval.
        """

        open def initial: SingleDenotation =
            """ The version of this SingleDenotation that was valid in the first phase
                of this run.
            """
            if (validFor.firstPhaseId == FirstPhaseId): self
            else:
                var current := nextInRun
                while (current.validFor > self.validFor): current := current.nextInRun
                current

        open def history: List[SingleDenotation] =
            b = new ListBuffer[SingleDenotation]
            var current := initial
            while:
                b += current
                current := current.nextInRun
                current `ne` initial
            : ()
            b.toList

        open def invalidateInheritedInfo(): Unit = ()
        """ Invalidate all caches and fields that depend on base classes and their contents"""

        private def updateValidity()(using Context): {self} =
            assert(  # mixing test pickler with debug printing can travel back in time  # no use to be picky when printing error messages
                ctx.runId >= validFor.runId or ctx.settings.YtestPickler.value or ctx.mode.`is`(Mode.Printing) or symbol.isOneOf(ValidForeverFlags) or ctx.tolerateErrorsForBestEffort,
                s"denotation {self} invalid in run {ctx.runId}. ValidFor: {validFor}"
            )
            var d: SingleDenotation := self
            while:
                d.validFor := Period(ctx.runId, d.validFor.firstPhaseId, d.validFor.lastPhaseId)
                d.invalidateInheritedInfo()
                d := d.nextInRun
                d `ne` self
            : ()
            self

        private def bringForward()(using Context): SingleDenotation =
            """ Move validity period of this denotation to a new run. Throw a StaleSymbol error
                if denotation is no longer valid.
                However, StaleSymbol error is not thrown in the following situations:

                 - If acceptStale returns true (e.g. because we are in the IDE),
                   update the symbol to the new version if it exists, or return
                   the old version otherwise.
                 - If the symbol did not have a denotation that was defined at the current phase
                   return a NoDenotation instead.
                 - If the symbol was first defined in one of the transform phases (after pickling), it should not
                   be visible in new runs, so also return a NoDenotation.
            """
            match self:
            case (symd: SymDenotation):
                if (stillValid(symd)): return updateValidity()
                if acceptStale(symd) and symd.initial.validFor.firstPhaseId <= ctx.lastPhaseId:
                    # New run might have fewer phases than old, so symbol might no longer be
                    # visible at all. TabCompleteTests have examples where this happens.
                    return symd.currentSymbol.denot.orElse(symd).updateValidity()
            case _: ()
            if (not symbol.exists): return updateValidity()
            if (not coveredInterval.containsPhaseId(ctx.phaseId)): return NoDenotation
            if (coveredInterval.firstPhaseId >= Phases.firstTransformPhase.id): return NoDenotation
            if (ctx.debug): traceInvalid(self)
            staleSymbolError

        private def nextDefined: SingleDenotation =
            """ The next defined denotation (following `nextInRun`) or an arbitrary
                undefined denotation, if all denotations in a `nextinRun` cycle are
                undefined.
            """
            var p1 := self
            var p2 := nextInRun
            while (p1.validFor == Nowhere and (p1 `ne` p2)):
                p1 := p1.nextInRun
                p2 := p2.nextInRun.nextInRun
            p1

        open def skipRemoved(using Context): SingleDenotation =
            """ Skip any denotations that have been removed by an installAfter or that
                are otherwise undefined.
            """
            if (validFor == Nowhere): nextDefined else: self

        open def current(using Context): SingleDenotation =
            """ Produce a denotation that is valid for the given context.
                Usually called when !(validFor contains ctx.period)
                (even though this is not a precondition).
                If the runId of the context is the same as runId of this denotation,
                the right flock member is located, or, if it does not exist yet,
                created by invoking a transformer (@See Transformers).
                If the runId's differ, but this denotation is a SymDenotation
                and its toplevel owner class or module
                is still a member of its enclosing package, then the whole flock
                is brought forward to be valid in the new runId. Otherwise
                the symbol is stale, which constitutes an internal error.
            """
            util.Stats.record("current")
            currentPeriod = ctx.period
            valid = validFor

            def assertNotPackage(d: SingleDenotation, transformer: DenotTransformer) =
                match d:
                case (d: ClassDenotation):
                    assert(
                        not d.`is`(Package),
                        s"illegal transformation of package denotation by transformer {transformer}"
                    )
                case _: ()

            def toNewRun =
                util.Stats.record("current.bringForward")
                if exists: initial.bringForward().current else: self

            def goForward: SingleDenotation =
                """ Brings this denotation forward to the current phase, in one loop over the phase plan. A run of identity
                    transformers is skipped in one step: they return the version unchanged, so its validity just extends.
                """
                targetPhase = currentPeriod.lastPhaseId
                nextTransformerAt = ctx.base.nextDenotTransformerId  # phase id => first linked transformer at or after it
                transformers = ctx.base.denotTransformers  # transformer id => its DenotTransformerInfo
                var cur := coveringOrLatest(self)
                while cur.validFor.lastPhaseId < targetPhase:
                    transformerId = nextTransformerAt(cur.validFor.lastPhaseId)
                    cur :=
                        if targetPhase <= transformerId: extend(cur, transformerId)
                        else:
                            info = transformers(transformerId)
                            if info.isIdentity: extend(cur, math.min(info.nextNonIdentity, nextTransformerAt(targetPhase)))
                            else: transformAt(info, cur)
                    cur := coveringOrLatest(cur)
                cur
            end goForward

            def coveringOrLatest(start: SingleDenotation): SingleDenotation =
                """ `start`, if it covers the current phase; else the later version that does, or else the latest version"""
                valid = start.validFor
                if currentPeriod.lastPhaseId <= valid.lastPhaseId: return start
                # search for containing period as long as nextInRun increases.
                var cur := start
                var next := cur.nextInRun
                while next.validFor > valid:
                    if next.validFor.contains(currentPeriod): return next
                    cur := next
                    next := next.nextInRun
                cur

            def extend(d: SingleDenotation, lastPhase: PhaseId): SingleDenotation =
                """ `d`, now also valid up to `lastPhase`"""
                d.validFor := d.validFor.withLastPhaseId(lastPhase)
                d

            def transformAt(info: DenotTransformerInfo, d: SingleDenotation): SingleDenotation =
                """ `d` brought forward over `info.transformer`: its result, installed as the next version if it is new.

                    The transform runs in the context, temporarily updated with the transformer's phase instead of creating a
                    new one. This is done for performance. We cut down on about 30% of context
                    creations that way, and also avoid phase caches in contexts to get large.
                    To work correctly, we need to demand that the context with the new phase
                    is not retained in the result.
                """
                mutCtx = ctx.asInstanceOf[FreshContext]

                transformed =
                    try:
                        mutCtx.setPeriod(info.transformerPeriod.inRun(currentPeriod.runId))
                        info.transformer.transform(d)
                    finally: mutCtx.setPeriod(currentPeriod)

                if transformed `eq` d: extend(d, info.lastPhaseId)
                else:
                    assertNotPackage(transformed, info.transformer)
                    transformed.insertAfter(d)
                    transformed.validFor := info.resultPeriod.inRun(currentPeriod.runId)
                    transformed

            def goBack: SingleDenotation =
                # currentPeriod < end of valid. If a full lap finds no version containing it,
                # currentPeriod precedes the first version, which we return.
                var cur := self
                var earliest := self
                var cnt := 0
                while not cur.validFor.contains(currentPeriod):
                    #println(s"searching: $cur at $currentPeriod, valid for ${cur.validFor}")
                    cur := cur.nextInRun
                    # Note: One might be tempted to add a `prev` field to get to the new denotation
                    # more directly here. I tried that, but it degrades rather than improves
                    # performance: Test setup: Compile everything in dotc and immediate subdirectories
                    # 10 times. Best out of 10: 18154ms with `prev` field, 17777ms without.
                    cnt += 1
                    if cur `eq` self: return earliest
                    if cur.validFor.firstPhaseId < earliest.validFor.firstPhaseId: earliest := cur
                    if cnt > MaxPossiblePhaseId: return atPhase(coveredInterval.firstPhaseId)(current)
                cur
            end goBack

            if valid == Nowhere:
                # can happen if we sit on a stale denotation which has been replaced
                # wholesale by an installAfter; in this case, proceed to the next
                # denotation and try again.
                nextDefined
            else if valid.runId != currentPeriod.runId: toNewRun
            else if currentPeriod > valid: goForward
            else: goBack
        end current

        private def demandOutsideDefinedMsg(using Context): String =
            s"demanding denotation of {self} at phase {ctx.phase}({ctx.phaseId}) outside defined interval: defined periods are{definedPeriodsString}"

        #[protected]# open def installAfter(phase: DenotTransformer)(using Context): Unit =
            """ Install this denotation to be the result of the given denotation transformer.
                This is the implementation of the same-named method in SymDenotations.
                It's placed here because it needs access to private fields of SingleDenotation.
            """
            targetId = phase.next.id
            if (ctx.phaseId != targetId): atPhase(phase.next)(installAfter(phase))
            else:
                current = symbol.current
                # println(s"installing $this after $phase/${phase.id}, valid = ${current.validFor}")
                # println(current.definedPeriodsString)
                self.validFor := Period(ctx.runId, targetId, current.validFor.lastPhaseId)
                if (current.validFor.firstPhaseId >= targetId):
                    current.replaceWith(self)
                    symbol.denot
                else:
                    # Let symbol point to updated denotation
                    # Without this we can get problems when we immediately recompute the denotation
                    # at another phase since the invariant that symbol used to point to a valid
                    # denotation is lost.

                    current.validFor := Period(ctx.runId, current.validFor.firstPhaseId, targetId - 1)
                    insertAfter(current)
                # println(current.definedPeriodsString)

        #[protected]# open def transformAfter(phase: DenotTransformer, f: SymDenotation => SymDenotation)(using Context): Unit =
            """ Apply a transformation `f` to all denotations in this group that start at or after
                given phase. Denotations are replaced while keeping the same validity periods.
            """
            var current := symbol.current
            while (current.validFor.firstPhaseId < phase.id and (current.nextInRun.validFor > current.validFor)):
                current := current.nextInRun
            var hasNext := True
            while ((current.validFor.firstPhaseId >= phase.id) and hasNext):
                val current1: SingleDenotation = f(current.asSymDenotation)
                if (current1 `ne` current):
                    current1.validFor := current.validFor
                    current.replaceWith(current1)
                hasNext := current1.nextInRun.validFor > current1.validFor
                current := current1.nextInRun

        private def insertAfter(prev: SingleDenotation) =
            """ Insert this denotation so that it follows `prev`."""
            self.nextInRun := prev.nextInRun
            prev.nextInRun := self

        private[dotc] open def replaceWith(newd: SingleDenotation): Unit =
            """ Insert this denotation instead of `old`.
                Also ensure that `old` refers with `nextInRun` to this denotation
                and set its `validFor` field to `Nowhere`. This is necessary so that
                references to the old denotation can be brought forward via `current`
                to a valid denotation.

                The code to achieve this is subtle in that it works correctly
                whether the replaced denotation is the only one in its cycle or not.
            """
            var prev := self
            while (prev.nextInRun `ne` self): prev := prev.nextInRun
            # order of next two assignments is important!
            prev.nextInRun := newd
            newd.nextInRun := nextInRun
            validFor := Nowhere
            nextInRun := newd

        open def staleSymbolError(using Context): Nothing =
            if symbol.lastKnownDenotation.isPackageObject and ctx.run != None and ctx.run.nn.isCompilingSuspended:
                raise StaleSymbolTypeError(symbol)
            else: raise StaleSymbolException(staleSymbolMsg)

        open def staleSymbolMsg(using Context): String =
            def ownerMsg =
                match self:
                case (denot: SymDenotation): s"in {denot.owner}"
                case _: ""

            s"stale symbol; {self}#{symbol.id} {ownerMsg}, defined in {validFor}, is referred to in run {ctx.period}"

        open def coveredInterval(using Context): Period =
            """ The period (interval of phases) for which there exists
                a valid denotation in this flock.
            """
            var cur := self
            var cnt := 0
            var interval := validFor
            while:
                cur := cur.nextInRun
                cnt += 1
                assert(cnt <= MaxPossiblePhaseId, demandOutsideDefinedMsg)
                interval |= cur.validFor
                cur `ne` self
            : ()
            interval

        open def showDcl(using Context): String = ctx.printer.dclText(self).show
        """ Show declaration string; useful for showing declarations
            as seen from subclasses.
        """

        override open def toString: String =
            if (symbol == NoSymbol): symbol.toString else: s"<SingleDenotation of type {infoOrCompleter}>"

        open def definedPeriodsString(using Context): String =
            """ Show all defined periods and the info of the denotation at each"""
            var sb := new StringBuilder
            var cur := self
            var cnt := 0
            while:
                sb.append(i" {cur.validFor.toString}:{cur.infoOrCompleter}")
                cur := cur.nextInRun
                cnt += 1
                if (cnt > MaxPossiblePhaseId):
                    sb.append(" ...")
                    cur := self
                cur `ne` self
            : ()
            sb.toString

        # ------ PreDenotation ops ----------------------------------------------

        def first: SingleDenotation = self
        def last: SingleDenotation = self

        open def matches(other: SingleDenotation)(using Context): Boolean =
            symbol.hasTargetName(other.symbol.targetName) and matchesLoosely(other)

        open def matchesLoosely(other: SingleDenotation, alwaysCompareTypes: Boolean = False)(using Context): Boolean =
            """ `matches` without a target name check.

                For definitions coming from different languages, we pick a common
                language to compute their signatures. This allows us for example to
                override some Java definitions from Scala even if they have a different
                erasure (see i8615b, i9109b), Erasure takes care of adding any necessary
                bridge to make this work at runtime.
            """
            if isType: True
            else:
                thisLanguage = SourceLanguage(symbol)
                otherLanguage = SourceLanguage(other.symbol)
                commonLanguage = SourceLanguage.commonLanguage(thisLanguage, otherLanguage)
                sig = signature(commonLanguage)
                otherSig = other.signature(commonLanguage)
                match sig.matchDegree(otherSig):
                case FullMatch: not alwaysCompareTypes or info.matches(other.info)
                # A Scala zero-parameter method and a Scala non-method always match.

                # Java allows defining both a field and a zero-parameter method with the same name,
                # so they must not match.

                # A Java field never matches a Scala method.
                case MethodNotAMethodMatch:
                    not ctx.erasedTypes and:
                        if not thisLanguage.isJava and not otherLanguage.isJava: True
                        else if thisLanguage.isJava and otherLanguage.isJava: False
                        else if thisLanguage.isJava: symbol.`is`(Method)
                        else: #[ otherLanguage.isJava ]# other.symbol.`is`(Method)
                case ParamMatch:
                    # The signatures do not tell us enough to be sure about matching
                    not ctx.erasedTypes and info.matches(other.info)
                case noMatch: False

        open def mapInherited(ownDenots: PreDenotation, prevDenots: PreDenotation, pre: Type)(using Context): SingleDenotation =
            if hasUniqueSym and prevDenots.containsSym(symbol): NoDenotation
            else if isType: filterDisjoint(ownDenots).asSeenFrom(pre)
            else: asSeenFrom(pre).filterDisjoint(ownDenots)

        open def filterWithPredicate(p: SingleDenotation => Boolean): SingleDenotation =
            if (p(self)): self else: NoDenotation

        open def filterDisjoint(denots: PreDenotation)(using Context): SingleDenotation =
            if (denots.exists and denots.matches(self)): NoDenotation else: self

        open def filterWithFlags(required: FlagSet, excluded: FlagSet)(using Context): SingleDenotation =
            realExcluded =
                if ctx.isAfterTyper or ctx.mode.`is`(Mode.ResolveFromTASTy): excluded else: excluded | Invisible

            def symd: SymDenotation =
                match self:
                case (symd: SymDenotation): symd
                case _: symbol.denot

            if not required.isEmpty and not symd.isAllOf(required) or symd.isOneOf(realExcluded): NoDenotation
            else: self

        open def aggregate[T](f: SingleDenotation => T, g: (T, T) => T): T = f(self)
        type AsSeenFromResult = SingleDenotation

        #[protected]# open def computeAsSeenFrom(pre: Type)(using Context): SingleDenotation =
            symbol = self.symbol

            owner =
                match self:
                case (thisd: SymDenotation): thisd.owner
                case _: if (symbol.exists): symbol.owner else: NoSymbol

            def derived(info: Type) =
                """ The derived denotation with the given `info` transformed with `asSeenFrom`.

                    As a performance hack, we might reuse an existing SymDenotation,
                    instead of creating a new denotation with a given `prefix`,
                    see `Config.reuseSymDenotations`.
                """
                def needsPrefix =
                    """ Do we need to return a denotation with a prefix set?"""
                    # For opaque types, the prefix is used in `ElimOpaques#transform`,
                    # without this i7159.scala would fail when compiled from tasty.
                    symbol.`is`(Opaque)

                derivedInfo = info.asSeenFrom(pre, owner)
                if Config.reuseSymDenotations and self.isInstanceOf[SymDenotation] and (derivedInfo `eq` info) and not needsPrefix:
                    self
                else: derivedSingleDenotation(symbol, derivedInfo, pre)
            end derived

            # Tt could happen that we see the symbol with prefix `this` as a member a different class
            # through a self type and that it then has a different info. In this case we have to go
            # through the asSeenFrom to switch the type back. Test case is pos/i9352.scala.
            def hasOriginalInfo: Boolean =
                match self:
                case (sd: SymDenotation): True
                case _: info `eq` symbol.info

            def ownerIsPrefix =
                match pre:
                case (pre: ThisType): pre.sameThis(owner.thisType)
                case _: False

            if not owner.membersNeedAsSeenFrom(pre) and (not ownerIsPrefix or hasOriginalInfo) or symbol.`is`(NonMember):
                self
            else if symbol.isAllOf(ClassTypeParam):
                arg = symbol.typeRef.argForParam(pre, widenAbstract = True)
                if arg.exists: derivedSingleDenotation(symbol, normalizedArgBounds(arg.bounds), pre)
                else: derived(symbol.info)
            else: derived(symbol.info)

        private def normalizedArgBounds(argBounds: TypeBounds)(using Context): TypeBounds =
            """ The argument bounds, possibly intersected with the parameter's info TypeBounds,
                if the latter is not F-bounded and does not refer to other type parameters
                of the same class, and the intersection is provably nonempty.
            """
            if symbol.isCompleted and not hasBoundsDependingOnParamsOf(symbol.owner):
                val TypeBounds(lo, hi) as combined = symbol.info.bounds & argBounds
                if (lo `frozen_<:<` hi): combined else: argBounds
            else: argBounds

        private def hasBoundsDependingOnParamsOf(cls: Symbol)(using Context): Boolean =
            acc =
                new TypeAccumulator[Boolean]:
                    def apply(x: Boolean, tp: Type): Boolean =
                        match tp:
                        case (_: LazyRef): True
                        case (tp: TypeRef) if tp.symbol.isAllOf(ClassTypeParam) and tp.symbol.owner == cls: True
                        case _: foldOver(x, tp)

            acc(False, symbol.info)

    abstract class NonSymSingleDenotation(symbol: Symbol, initInfo: Type, override open val prefix: Type) extends SingleDenotation(symbol, initInfo, initInfo.isInstanceOf[TypeType]):
        open def infoOrCompleter: Type = initInfo

    open class UniqueRefDenotation(symbol: Symbol, initInfo: Type, initValidFor: Period, prefix: Type) extends NonSymSingleDenotation(symbol, initInfo, prefix):
        validFor := initValidFor
        override open def hasUniqueSym: Boolean = True

        #[protected]# open def newLikeThis(s: Symbol, i: Type, pre: Type, isRefinedMethod: Boolean)(using Context): SingleDenotation =
            if isRefinedMethod: new JointRefDenotation(s, i, currentStablePeriod, pre, isRefinedMethod)
            else: new UniqueRefDenotation(s, i, currentStablePeriod, pre)

    open class JointRefDenotation(symbol: Symbol, initInfo: Type, initValidFor: Period, prefix: Type, override open val isRefinedMethod: Boolean) extends NonSymSingleDenotation(symbol, initInfo, prefix):
        validFor := initValidFor
        override open def hasUniqueSym: Boolean = False

        #[protected]# open def newLikeThis(s: Symbol, i: Type, pre: Type, isRefinedMethod: Boolean)(using Context): SingleDenotation =
            new JointRefDenotation(s, i, currentStablePeriod, pre, isRefinedMethod)

    open class ErrorDenotation(using Context) extends NonSymSingleDenotation(NoSymbol, NoType, NoType):
        override open def exists: Boolean = False
        override open def hasUniqueSym: Boolean = False
        validFor := Period.allInRun(ctx.runId)

        #[protected]# open def newLikeThis(s: Symbol, i: Type, pre: Type, isRefinedMethod: Boolean)(using Context): SingleDenotation =
            self

    case class MissingRef(owner: SingleDenotation, name: Name)(using Context) extends ErrorDenotation:
        """ An error denotation that provides more info about the missing reference.
            Produced by staticRef, consumed by requiredSymbol.
        """
        val ex: Exception = new Exception  # DEBUG

    case class NoQualifyingRef(alts: List[SingleDenotation])(using Context) extends ErrorDenotation
    """ An error denotation that provides more info about alternatives
        that were found but that do not qualify.
        Produced by staticRef, consumed by requiredSymbol.
    """

    def isDoubleDef(sym1: Symbol, sym2: Symbol)(using Context): Boolean =
        """ A double definition"""
        sym1.exists and sym2.exists and (sym1 `ne` sym2) and (sym1.effectiveOwner `eq` sym2.effectiveOwner) and not sym1.`is`(Bridge)
        and not sym2.`is`(Bridge)

    # --- Overloaded denotations and predenotations -------------------------------------------------

    trait MultiPreDenotation extends PreDenotation:
        def denot1: PreDenotation
        def denot2: PreDenotation
        assert(
            denot1.exists and denot2.exists,
            s"Union of non-existing denotations ({denot1}) and ({denot2})"
        )
        open def first: Denotation = denot1.first
        open def last: Denotation = denot2.last

        open def matches(other: SingleDenotation)(using Context): Boolean =
            denot1.matches(other) or denot2.matches(other)

        open def mapInherited(owndenot: PreDenotation, prevdenot: PreDenotation, pre: Type)(using Context): PreDenotation =
            derivedUnion(
                denot1.mapInherited(owndenot, prevdenot, pre),
                denot2.mapInherited(owndenot, prevdenot, pre)
            )

        open def filterWithPredicate(p: SingleDenotation => Boolean): PreDenotation =
            derivedUnion(denot1.filterWithPredicate(p), denot2.filterWithPredicate(p))

        open def filterDisjoint(denot: PreDenotation)(using Context): PreDenotation =
            derivedUnion(denot1.filterDisjoint(denot), denot2.filterDisjoint(denot))

        open def filterWithFlags(required: FlagSet, excluded: FlagSet)(using Context): PreDenotation =
            derivedUnion(denot1.filterWithFlags(required, excluded), denot2.filterWithFlags(required, excluded))

        open def aggregate[T](f: SingleDenotation => T, g: (T, T) => T): T =
            g(denot1.aggregate(f, g), denot2.aggregate(f, g))

        #[protected]# open def derivedUnion(denot1: PreDenotation, denot2: PreDenotation) =
            if ((denot1 `eq` self.denot1) and (denot2 `eq` self.denot2)): self else: denot1 `union` denot2

    case class DenotUnion(denot1: PreDenotation, denot2: PreDenotation) extends MultiPreDenotation:
        def exists: Boolean = True

        def toDenot(pre: Type)(using Context): Denotation =
            denot1.toDenot(pre).meet(denot2.toDenot(pre), pre)

        def containsSym(sym: Symbol): Boolean = denot1.containsSym(sym) or denot2.containsSym(sym)
        type AsSeenFromResult = PreDenotation

        def computeAsSeenFrom(pre: Type)(using Context): PreDenotation =
            derivedUnion(denot1.asSeenFrom(pre), denot2.asSeenFrom(pre))

    case class MultiDenotation(denot1: Denotation, denot2: Denotation) extends Denotation(NoSymbol, NoType, isType = False), MultiPreDenotation:
        """ An overloaded denotation consisting of the alternatives of both given denotations."""
        validFor := denot1.validFor & denot2.validFor
        def infoOrCompleter: Type = multiHasNot("info")
        def hasUniqueSym: Boolean = False
        def name(using Context): Name = denot1.name
        def signature(using Context): Signature = Signature.OverloadedSignature

        def atSignature(sig: Signature, targetName: Name, site: Type, relaxed: Boolean)(using Context): Denotation =
            if (sig `eq` Signature.OverloadedSignature): self
            else:
                derivedUnionDenotation(
                    denot1.atSignature(sig, targetName, site, relaxed),
                    denot2.atSignature(sig, targetName, site, relaxed)
                )

        def current(using Context): Denotation = derivedUnionDenotation(denot1.current, denot2.current)

        def altsWith(p: Symbol => Boolean): List[SingleDenotation] =
            denot1.altsWith(p) ++ denot2.altsWith(p)

        def suchThat(p: Symbol => Boolean)(using Context): SingleDenotation =
            sd1 = denot1.suchThat(p)
            sd2 = denot2.suchThat(p)
            if sd1.exists:
                if sd2.exists:
                    raise:
                        TypeError:
                            em"Failure to disambiguate overloaded reference with\n                |  {denot1.symbol.showLocated}: {denot1.info}  and\n                |  {denot2.symbol.showLocated}: {denot2.info}"
                else: sd1
            else: sd2

        override def filterWithPredicate(p: SingleDenotation => Boolean): Denotation =
            derivedUnionDenotation(denot1.filterWithPredicate(p), denot2.filterWithPredicate(p))

        def hasAltWith(p: SingleDenotation => Boolean): Boolean =
            denot1.hasAltWith(p) or denot2.hasAltWith(p)

        def accessibleFrom(pre: Type, superAccess: Boolean)(using Context): Denotation =
            d1 = denot1.accessibleFrom(pre, superAccess)
            d2 = denot2.accessibleFrom(pre, superAccess)
            if (not d1.exists): d2
            else if (not d2.exists): d1
            else: derivedUnionDenotation(d1, d2)

        def mapInfo(f: Type => Type)(using Context): Denotation =
            derivedUnionDenotation(denot1.mapInfo(f), denot2.mapInfo(f))

        def derivedUnionDenotation(d1: Denotation, d2: Denotation): Denotation =
            if ((d1 `eq` denot1) and (d2 `eq` denot2)): self
            else if (not d1.exists): d2
            else if (not d2.exists): d1
            else: MultiDenotation(d1, d2)

        type AsSeenFromResult = Denotation

        def computeAsSeenFrom(pre: Type)(using Context): Denotation =
            derivedUnionDenotation(denot1.asSeenFrom(pre), denot2.asSeenFrom(pre))

        override def toString: String = alternatives.mkString(" <and> ")

        private def multiHasNot(op: String): Nothing =
            raise:
                new UnsupportedOperationException(s"multi-denotation with alternatives {alternatives} does not implement operation {op}")

    def staticRef(path: Name, generateStubs: Boolean = True, isPackage: Boolean = False)(using Context): Denotation =
        """ The current denotation of the static reference given by path,
            or a MissingRef or NoQualifyingRef instance, if it does not exist.
            if generateStubs is set, generates stubs for missing top-level symbols
        """
        def select(prefix: Denotation, selector: Name): Denotation =
            owner = prefix.disambiguate(_.info.isParameterless)

            def isPackageFromCoreLibMissing: Boolean =
                # if the scala package is missing, the stdlib must be missing
                owner.symbol == defn.RootClass and selector == nme.scala

            if (owner.exists):
                result = if (isPackage): owner.info.decl(selector) else: owner.info.member(selector)
                if (result.exists): result
                else if (isPackageFromCoreLibMissing): raise new MissingCoreLibraryException(selector.toString)
                else:
                    alt = if (generateStubs): missingHook(owner.symbol.moduleClass, selector) else: NoSymbol
                    if (alt.exists): alt.denot else: MissingRef(owner, selector)
            else: owner

        def recur(path: Name, wrap: TermName => Name = identity): Denotation =
            match path:
            case (path: TypeName): recur(path.toTermName, n => n.toTypeName)
            case ModuleClassName(underlying): recur(underlying, n => wrap(ModuleClassName(n)))
            case QualifiedName(prefix, selector): select(recur(prefix), wrap(selector))
            case AnyQualifiedName(prefix, _) as qn: recur(prefix, n => wrap(qn.info.mkString(n).toTermName))
            case (path: SimpleName):
                def recurSimple(len: Int, wrap: TermName => Name): Denotation =
                    point = path.lastIndexOf(c'.', len - 1)
                    selector = wrap(path.slice(point + 1, len).asTermName)

                    prefix =
                        if (point > 0): recurSimple(point, identity)
                        else if (selector.isTermName): defn.RootClass.denot
                        else: defn.EmptyPackageClass.denot

                    select(prefix, selector)

                recurSimple(path.length, wrap)

        run = ctx.run
        if run == None: recur(path) else: run.staticRefs.getOrElseUpdate(path, recur(path))

    def missingHook(owner: Symbol, name: Name)(using Context): Symbol =
        """ If we are looking for a non-existing term name in a package,
            assume it is a package for which we do not have a directory and
            enter it.
        """
        if (owner.`is`(Package) and name.isTermName):
            newCompletePackageSymbol(owner, name.asTermName).entered
        else: NoSymbol

    trait StaleSymbol extends Exception

    open class StaleSymbolException(msg: => String) extends Exception, StaleSymbol:
        """ An exception for accessing symbols that are no longer valid in current run"""
        util.Stats.record("stale symbol")
        override open def getMessage(): String = msg

    open class StaleSymbolTypeError(symbol: Symbol)(using Context) extends TypeError, StaleSymbol:
        """ An exception that is at the same type a StaleSymbol and a TypeError.
            Sine it is a TypeError it can be reported as a nroaml error instead of crashing
            the compiler.
        """
        open def toMessage(using Context) =
            em"Cyclic macro dependency; macro refers to a toplevel symbol in {symbol.source} from which the macro is called"
