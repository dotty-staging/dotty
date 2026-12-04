# package dotty.tools.dotc
# package core
from .core import *
from .Types import *
from .Contexts import *
from .Symbols import *
from .SymDenotations import *
from .Names import *
from .NameOps import *
from .StdNames import *
from .NameKinds import *
from .Flags import *
from .Decorators import *
from .Constants import Constant
from .Annotations import Annotation
from .Phases import *
from .ast.tpd import Literal
from .transform import Mixin
from .dotty.tools.dotc.transform.sjs.JSSymUtils import sjsNeedsField
from scala.annotation import tailrec

open class SymUtils:
    extension (_self_ : Symbol):
        open def directlyInheritedTraits(using Context): List[ClassSymbol] =
            """ All traits implemented by a class or trait except for those inherited
                through the superclass. Traits are given in the order they appear in the
                parents clause (which is the reverse of their order in baseClasses)
            """
            superCls = _self_.asClass.superClass
            baseClasses = _self_.asClass.baseClasses
            if (baseClasses.isEmpty): Nil
            else:
                def recur(bcs: List[ClassSymbol], acc: List[ClassSymbol]): List[ClassSymbol] =
                    match bcs:
                    case bc :: bcs1: if bc `eq` superCls: acc else: recur(bcs1, bc :: acc)
                    case nil: acc

                recur(baseClasses.tail, Nil)

        open def mixins(using Context): List[ClassSymbol] =
            """ All traits implemented by a class, except for those inherited through the superclass.
                The empty list if `self` is a trait.
            """
            if (_self_.`is`(Trait)): Nil else: directlyInheritedTraits

        open def isTypeTest(using Context): Boolean =
            _self_ == defn.Any_isInstanceOf or _self_ == defn.Any_typeTest

        open def isTypeCast(using Context): Boolean =
            _self_ == defn.Any_asInstanceOf or _self_ == defn.Any_typeCast

        open def isTypeTestOrCast(using Context): Boolean = isTypeCast or isTypeTest
        open def isThreadUnsafe(using Context): Boolean = _self_.hasAnnotation(defn.ThreadUnsafeAnnot)
        open def isVolatile(using Context): Boolean = _self_.hasAnnotation(defn.VolatileAnnot)
        open def isAnyOverride(using Context): Boolean = _self_.`is`(Override) or _self_.`is`(AbsOverride)
        # careful: AbsOverride is a term only flag. combining with Override would catch only terms.

        open def isSuperAccessor(using Context): Boolean = _self_.name.`is`(SuperAccessorName)
        open def isNoValue(using Context): Boolean = _self_.`is`(Package) or _self_.isAllOf(JavaModule)

        open def isUniversalTrait(using Context): Boolean =
            _self_.`is`(Trait) and _self_.asClass.parentSyms.head == defn.AnyClass

        open def isParamOrAccessor(using Context): Boolean =
            """ Is this a type or term parameter or a term parameter accessor?"""
            _self_.`is`(Param) or _self_.`is`(ParamAccessor)

        open def derivesFromJavaEnum(using Context) =
            _self_.`is`(Enum, butNot = Case)
            and _self_.info.parents.exists(p => p.typeSymbol == defn.JavaEnumClass)

        open def isConversionClass(using Context): Boolean =
            _self_.derivesFrom(defn.ConversionClass) or _self_.derivesFrom(defn.ImplicitConversionClass)

        open def isDerivedValueClass(using Context): Boolean =
            _self_.isClass and:
                d = _self_.denot
                not d.isRefinementClass and d.isValueClass and (d.initial.symbol `ne` defn.AnyValClass) and #[ Compare the initial symbol because AnyVal does not exist after erasure ]# (d.initial.symbol `ne` defn.NullClass)
                and not d.isPrimitiveValueClass

        open def isContextBoundCompanion(using Context): Boolean =
            _self_.`is`(Synthetic) and _self_.infoOrCompleter.isContextBoundCompanion

        open def isDummyCaptureParam(using Context): Boolean =
            _self_.`is`(PhantomSymbol) and _self_.infoOrCompleter.typeSymbol != defn.CBCompanion

        open def whyNotGenericProduct(using Context): String =
            """ Is this a case class for which a product mirror is generated?
                Excluded are value classes, abstract classes and case classes with more than one
                parameter section.
            """
            def canAccessCtor: Boolean =
                """ for a case class, if it will have an anonymous mirror,
                    check that its constructor can be accessed
                    from the calling scope.
                """
                def isAccessible(sym: Symbol): Boolean = ctx.owner.isContainedIn(sym)
                def isSub(sym: Symbol): Boolean = ctx.owner.ownersIterator.exists(_.derivesFrom(sym))
                ctor = _self_.primaryConstructor
                (not ctor.isOneOf(Private | Protected) or isSub(_self_))  # we cant access the ctor because we do not extend cls
                and (not ctor.privateWithin.exists or isAccessible(ctor.privateWithin))
                # check scope is compatible

            def companionMirror = _self_.useCompanionAsProductMirror
            if (not _self_.`is`(CaseClass)): "it is not a case class"
            else if (_self_.`is`(Abstract)): "it is an abstract class"
            else if (_self_.primaryConstructor.info.paramInfoss.length != 1):
                "it takes more than one parameter list"
            else if _self_.isDerivedValueClass: "it is a value class"
            else if (not (companionMirror or canAccessCtor)):
                s"the constructor of {_self_} is inaccessible from the calling scope."
            else: ""
        end whyNotGenericProduct

        open def isGenericProduct(using Context): Boolean = whyNotGenericProduct.isEmpty

        open def sanitizedDescription(using Context): String =
            if _self_.isConstructor: i"constructor of {_self_.owner.sanitizedDescription}"
            else if _self_.isAnonymousFunction: i"anonymous function of type {_self_.info}"
            else if _self_.`is`(ModuleClass): _self_.sourceModule.sanitizedDescription
            else if _self_.name.toString.contains(c'$'): _self_.owner.sanitizedDescription
            else: _self_.show

        open def isOldStyleImplicitConversion(directOnly: Boolean = False, forImplicitClassOnly: Boolean = False)(using Context): Boolean =
            """ Is this an old style implicit conversion?
                @param directOnly            only consider explicitly written methods
                @param forImplicitClassOnly  only consider methods generated from implicit classes
            """
            _self_.`is`(Implicit) and _self_.info.stripPoly.matchWith:
                case MethodType(_ :: Nil) as mt if not mt.isImplicitMethod:
                    if _self_.isCoDefinedGiven(mt.finalResultType.typeSymbol): not directOnly
                    else: not forImplicitClassOnly
                case _: False

        open def isGivenInstanceSummoner(using Context): Boolean =
            """ Is this the method that summons a structural given instance?"""
            def isCodefined(info: Type): Boolean =
                match info.stripPoly:
                case (mt: MethodType):
                    # given summoner can only have contextual params
                    mt.isImplicitMethod and isCodefined(mt.resultType)
                case (mt: ExprType): isCodefined(mt.resultType)
                case res: _self_.isCoDefinedGiven(res.typeSymbol)

            _self_.isAllOf(GivenMethod) and isCodefined(_self_.info)

        # TODO Scala 3.x: only check for inline vals (no final ones)
        open def isInlineVal(using Context) =
            _self_.isOneOf(FinalOrInline, butNot = Mutable)
            and (not _self_.`is`(Method) or _self_.`is`(Accessor))

        open def useCompanionAsProductMirror(using Context): Boolean =
            _self_.linkedClass.exists and not _self_.`is`(Scala2x) and not _self_.linkedClass.`is`(Case)

        open def useCompanionAsSumMirror(using Context): Boolean =
            def companionExtendsSum(using Context): Boolean =
                _self_.linkedClass.isSubClass(defn.Mirror_SumClass)

            # If the sum type is compiled from source, and `self` is a "generic sum"
            # then its companion object will become a sum mirror in `posttyper`. (This method
            # can be called from `typer` when summoning a Mirror.)
            # However if `self` is from a binary file, then we should check that its companion
            # subclasses `Mirror.Sum`. e.g. before Scala 3.1, hierarchical sum types were not
            # considered "generic sums", so their companion would not cache the mirror.
            # Companions from TASTy will already be typed as `Mirror.Sum`.
            not _self_.`is`(Scala2x) and _self_.linkedClass.exists and not _self_.linkedClass.`is`(Case)
            and (_self_.isDefinedInSource or companionExtendsSum)

        open def whyNotGenericSum(pre: Type)(using Context): String =
            """ Is this a sealed class or trait for which a sum mirror is generated?
                It must satisfy the following conditions:
                 - it has at least one child class or object
                 - none of its children are anonymous classes
                 - all of its children are addressable through a path from the parent class
                   and also the location of the generated mirror.
                 - all of its children are generic products, singletons, or generic sums themselves.
            """
            if (not _self_.`is`(Sealed)): s"it is not a sealed {_self_.kindString}"
            else if (not _self_.isOneOf(AbstractOrTrait)): "it is not an abstract class"
            else:
                children = _self_.children
                companionMirror = _self_.useCompanionAsSumMirror
                ownerScope = if pre.isInstanceOf[SingletonType]: pre.classSymbols else: Nil

                def problem(child: Symbol) =
                    def accessibleMessage(sym: Symbol): String =
                        def inherits(sym: Symbol, scope: Symbol): Boolean =
                            not scope.`is`(Package) and (scope.derivesFrom(sym) or inherits(sym, scope.owner))

                        def isVisibleToParent(sym: Symbol): Boolean =
                            _self_.isContainedIn(sym) or sym.`is`(Module) and isVisibleToParent(sym.owner)

                        def isVisibleToScope(sym: Symbol): Boolean =
                            def isReachable: Boolean = ctx.owner.isContainedIn(sym)
                            def isMemberOfPrefix: Boolean = ownerScope.exists(inherits(sym, _))
                            isReachable or isMemberOfPrefix or sym.`is`(Module) and isVisibleToScope(sym.owner)

                        if not isVisibleToParent(sym): i"to its parent {_self_}"
                        else if not companionMirror and not isVisibleToScope(sym): i"to call site {ctx.owner}"
                        else: ""
                    end accessibleMessage

                    childAccessible = accessibleMessage(child.owner)
                    if (child == _self_): "it has anonymous or inaccessible subclasses"  # its a singleton enum value
                    else if (not childAccessible.isEmpty): i"its child {child} is not accessible {childAccessible}"
                    else if (not child.isClass): ""
                    else:
                        s = child.whyNotGenericProduct
                        if s.isEmpty: s
                        else if child.`is`(Sealed):
                            s = child.whyNotGenericSum(pre)
                            if s.isEmpty: s else: i"its child {child} is not a generic sum because {s}"
                        else: i"its child {child} is not a generic product because {s}"

                if (children.isEmpty): "it does not have subclasses"
                else: children.map(problem).find(not _.isEmpty).getOrElse("")

        open def isGenericSum(pre: Type)(using Context): Boolean = whyNotGenericSum(pre).isEmpty

        def skipConstructor(using Context): Symbol =
            """ If this is a constructor, its owner: otherwise this."""
            if (_self_.isConstructor): _self_.owner else: _self_

        def enclosure(using Context): Symbol =
            """ The closest properly enclosing method or class of this symbol."""
            _self_.owner.enclosingMethodOrClass

        @tailrec def enclosingMethodOrClass(using Context): Symbol =
            """ The closest enclosing method or class of this symbol"""
            if (_self_.`is`(Method) or _self_.isClass): _self_
            else if (_self_.exists): _self_.owner.enclosingMethodOrClass
            else: NoSymbol

        @tailrec def enclosingMethodOrClassOrObject(using Context): Symbol =
            """ The closest enclosing method, class or object of this symbol.
                Module references get mapped to their moduleClasses.
            """
            if _self_.`is`(Method) or _self_.isClass: _self_
            else if _self_.`is`(ModuleVal): _self_.moduleClass
            else if _self_.exists: _self_.owner.enclosingMethodOrClassOrObject
            else: NoSymbol

        open def subst(`from`: List[Symbol], to: List[Symbol]): Symbol =
            """ Apply symbol/symbol substitution to this symbol"""
            @tailrec def loop(`from`: List[Symbol], to: List[Symbol]): Symbol =
                if (`from`.isEmpty): _self_
                else if (_self_ `eq` `from`.head): to.head
                else: loop(`from`.tail, to.tail)

            loop(`from`, to)

        open def accessorNamed(name: TermName)(using Context): Symbol =
            _self_.owner.info.decl(name).suchThat(_.`is`(Accessor)).symbol

        open def caseAccessors(using Context): List[Symbol] = _self_.info.decls.filter(_.`is`(CaseAccessor))

        open def getter(using Context): Symbol =
            if (_self_.isGetter): _self_ else: accessorNamed(_self_.asTerm.name.getterName)

        open def setter(using Context): Symbol =
            if (_self_.isSetter): _self_ else: accessorNamed(_self_.asTerm.name.setterName)

        open def traitSetter(using Context): Symbol =
            if (_self_.name.`is`(TraitSetterName)): _self_
            else: accessorNamed(Mixin.traitSetterName(_self_.asTerm))

        open def field(using Context): Symbol =
            thisName = _self_.name.asTermName

            fieldName =
                if (_self_.hasAnnotation(defn.ScalaStaticAnnot)): thisName.getterName else: thisName.fieldName

            _self_.owner.info.decl(fieldName).suchThat(not _.`is`(Method)).symbol

        open def paramNamed(name: Name)(using Context): Symbol =
            _self_.rawParamss.nestedFind(_.name == name).getOrElse(NoSymbol)

        open def isConstExprFinalVal(using Context): Boolean =
            """ Is this symbol a constant expression final val?

                This is the case if all of the following are true:

                - it is a `final val`,
                - its result type is a `ConstantType`, and
                - it does not need an explicit field because of Scala.js semantics (see `JSSymUtils.sjsNeedsField`).

                Constant expression final vals do not need an explicit field to store
                their value. See the Memoize-Mixin-Constructors phase trio.
            """
            atPhaseNoLater(erasurePhase)(_self_.`is`(Final) and not _self_.isMutableVarOrAccessor and _self_.info.resultType.isInstanceOf[ConstantType])
            and not _self_.sjsNeedsField

        open def constExprFinalValConstantType(using Context): ConstantType =
            """ The `ConstantType` of a val known to be `isConstrExprFinalVal`.

                @pre `self.isConstantExprFinalVal` is true.
            """
            atPhaseNoLater(erasurePhase)(_self_.info.resultType.asInstanceOf[ConstantType])

        open def isField(using Context): Boolean =
            _self_.isTerm and not _self_.isOneOf(Method | PhantomSymbol | NonMember | Package)

        open def isEnumCase(using Context): Boolean = _self_.isAllOf(EnumCase, butNot = JavaDefined)

        open def withAnnotationsCarrying(`from`: Symbol, meta: Symbol, orNoneOf: Set[Symbol] = Set.empty)(using Context): {_self_} =
            _self_.addAnnotations(`from`.annotationsCarrying(Set(meta), orNoneOf))
            _self_

        open def isEnum(using Context): Boolean = _self_.`is`(Enum, butNot = JavaDefined)
        open def isEnumClass(using Context): Boolean = isEnum and not _self_.`is`(Case)

        open def isEnumAnonymClass(using Context): Boolean =
            """ Does this symbol refer to anonymous classes synthesized by enum desugaring?"""
            _self_.isAnonymousClass and (_self_.owner.name.eq(nme.DOLLAR_NEW) or _self_.owner.`is`(CaseVal))

        open def isInaccessibleChildOf(cls: Symbol)(using Context): Boolean =
            """ Is this symbol defined locally (i.e. at some level owned by a term) so that
                it cannot be seen from parent class `cls`?
            """
            def isAccessible(sym: Symbol, cls: Symbol): Boolean =
                if cls.isType and not cls.`is`(Package): isAccessible(sym, cls.owner)
                else: sym == cls or sym.`is`(Package) or sym.isType and isAccessible(sym.owner, cls)

            not isAccessible(_self_.owner, cls)

        open def hasAnonymousChild(using Context): Boolean = _self_.children.exists(_ `eq` _self_)

        open def isLocalToBlock(using Context): Boolean =
            """ Is this symbol directly owner by a term symbol, i.e., is it local to a block?"""
            _self_.owner.isTerm

        @tailrec def isLocal(using Context): Boolean =
            """ Is symbol directly or indirectly owned by a term symbol?"""
            owner = _self_.maybeOwner
            if (not owner.exists): False
            else if (isLocalToBlock): True
            else if (owner.`is`(Package)): False
            else: owner.isLocal

        open def isTypeSplice(using Context): Boolean =
            """ Is symbol a type splice operation?"""
            _self_ == defn.QuotedType_splice

        open def isScalaStatic(using Context): Boolean = _self_.hasAnnotation(defn.ScalaStaticAnnot)
        open def isDeprecated(using Context): Boolean = _self_.hasAnnotation(defn.DeprecatedAnnot)

        open def isDeclaredInfix(using Context): Boolean =
            """ Is symbol assumed or declared as an infix symbol?"""
            _self_.`is`(Infix)
            or _self_.name.isUnapplyName and _self_.owner.`is`(Module) and _self_.owner.linkedClass.`is`(Case) and _self_.owner.linkedClass.isDeclaredInfix

        open def isExperimental(using Context): Boolean = isFeatureAnnotated(defn.ExperimentalAnnot)
        """ Is symbol declared or inherits @experimental?"""

        open def isInExperimentalScope(using Context): Boolean =
            isInFeatureScope(defn.ExperimentalAnnot, _.isExperimental, _.isInExperimentalScope)

        open def isPreview(using Context): Boolean = isFeatureAnnotated(defn.PreviewAnnot)
        """ Is symbol declared or inherits @preview?"""

        open def isInPreviewScope(using Context): Boolean =
            isInFeatureScope(defn.PreviewAnnot, _.isPreview, _.isInPreviewScope)

        private inline def isFeatureAnnotated(checkAnnotaton: ClassSymbol)(using Context): Boolean =
            _self_.hasAnnotation(checkAnnotaton)
            or (_self_.maybeOwner.isClass and _self_.owner.hasAnnotation(checkAnnotaton))

        private inline def isInFeatureScope(checkAnnotation: ClassSymbol, checkSymbol: Symbol => Boolean, checkOwner: Symbol => Boolean)(using Context): Boolean =
            def isDefaultArgumentOfCheckedMethod =
                _self_.name.`is`(DefaultGetterName) and _self_.owner.isClass and:
                    overloads = _self_.owner.asClass.membersNamed(_self_.name.firstPart)
                    match overloads.filterWithFlags(HasDefaultParams, EmptyFlags):
                    case (denot: SymDenotation): checkSymbol(denot.symbol)
                    case _: False

            _self_.hasAnnotation(checkAnnotation) or isDefaultArgumentOfCheckedMethod
            or (not _self_.`is`(Package) and checkOwner(_self_.owner))

        open def isJavaRecord(using Context) =
            _self_.`is`(JavaDefined) and _self_.derivesFrom(defn.JavaRecordClass)

        open def declaredSelfTypeAsSeenFrom(site: Type)(using Context): Type =
            """ The declared self type of this class, as seen from `site`, stripping
                all refinements for opaque types.
            """
            extension (tp: Type):
                def stripOpaques: Type =
                    match tp:
                    case RefinedType(parent, name, _) if _self_.info.decl(name).symbol.isOpaqueAlias:
                        parent.stripOpaques
                    case _: tp

            _self_.asClass.givenSelfType.stripOpaques.asSeenFrom(site, _self_)

        open def deriveTargetNameAnnotation(original: Symbol, nameFn: Name => Name)(using Context): Unit =
            """ If `original` has a target name annotation, add one to this symbol as well
                such that the new target name is `original`'s target name transformed by `nameFn`.
            """
            if original.hasAnnotation(defn.TargetNameAnnot):
                _self_.addAnnotation:
                    Annotation(
                        defn.TargetNameAnnot,
                        Literal(Constant(nameFn(original.targetName).toString)).withSpan(original.span),
                        original.span
                    )

        open def localReturnType(using Context): Type =
            """ The return type as seen from the body of this definition. It is
                computed from the symbol's type by replacing param refs by param symbols.
            """
            if _self_.isConstructor: defn.UnitType
            else:
                def instantiateRT(info: Type, psymss: List[List[Symbol]]): Type =
                    match info:
                    case (info: PolyType): instantiateRT(info.instantiate(psymss.head.map(_.typeRef)), psymss.tail)
                    case (info: MethodType): instantiateRT(info.instantiate(psymss.head.map(_.termRef)), psymss.tail)
                    case info: info.widenExpr

                instantiateRT(_self_.info, _self_.paramSymss)

        open def returnProto(using Context): Type =
            """ The expected type of a return to `self` at the place indicated by the context.
                This is the local return type instantiated by the symbols of any context function
                closures that enclose the site of the return
            """
            def instantiateCFT(pt: Type, paramss: => List[List[Symbol]]): Type =
                """ If `pt` is a context function type, its return type. If the CFT
                   is dependent, instantiate with the parameters of the associated
                   anonymous function.
                   @param  paramss  the parameters of the anonymous functions
                                    enclosing the return expression
                """
                ift = defn.asContextFunctionType(pt)
                if ift.exists:
                    match ift.nonPrivateMember(nme.apply).info:
                    case (appType: MethodType):
                        instantiateCFT(appType.instantiate(paramss.head.map(_.termRef)), paramss.tail)
                else: pt

            def iftParamss =
                ctx.owner.ownersIterator.filter(_.`is`(Method, butNot = Accessor)).takeWhile(_.isAnonymousFunction).toList.reverse.map:
                    _.paramSymss.head

            instantiateCFT(_self_.localReturnType, iftParamss)
        end returnProto
end SymUtils
