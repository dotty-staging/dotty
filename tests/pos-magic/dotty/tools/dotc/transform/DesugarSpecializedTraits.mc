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
from .dotty.tools.dotc.reporting import VarianceInSpecializedTraitsLimitation
from .dotty.tools.dotc.transform.DesugarSpecializedTraits import isTopClassOrNothing
from .dotty.tools.dotc.inlines.Inlines import InlineTraitState
from .dotty.tools.dotc.core.Decorators import em

open class DesugarSpecializedTraits extends MiniPhase, IdentityDenotTransformer:
    from .SpecializationCache import CacheKind
    override open def phaseName: String = DesugarSpecializedTraits.name
    override open def description: String = DesugarSpecializedTraits.description
    override open def changesMembers: Boolean = False
    override open def changesParents: Boolean = True
    override open def runsAfter: Set[String] = Set("checkInlineTraits")
    override open def allowsImplicitSearch: Boolean = True

    private def newInterfaceTrait(specialization: Specialization, cache: SpecializationCache)(using Context): ClassSymbol =
        tm = specialization.getTypeMap

        inheritedParents =
            specialization.symbol.denot.info.parents.filterNot(_.typeSymbol == defn.ObjectClass).map(tm(_))

        # Parents may be specializable and so we need to specialize them as well
        # See ArrayIterator extends Iterator in specialized-trait-collections-example.scala

        inheritedParents `foreach` local:
            parent =>
                match (parent, specialization.span):
                case Specialization(spec) if spec.isSpecialized: addInterface(spec, cache)
                case _: ()

        # Order is depended on in Erasure::typedClassDef and TypeErasure:eraseParent
        # original trait, specialized to Foo[Int]

        # parents of the original trait in the form Foo[Int] (later specialized to Foo$sp$Int)
        parents =
            defn.ObjectType :: AppliedType(specialization.symbol.typeRef, specialization.specialization) :: inheritedParents

        # Create new trait
        # For specialized traits defined inside objects/classes etc, pre-Flatten the $sp$ and $impl$ def trees (i.e.
        # make them live in the enclosing package with the flattened name). We do this because it's easier than
        # finding the defining tree of the object, which would require scanning the whole file, and it
        # might be in another compilation unit / already compiled.

        # TODO: Show errors where they actually show up in the inline trait and not at the type of the user
        # which is very confusing. Need to use the inline stack (i.e. "this location contains code inlined from ...").
        # In particular if the user does not specify the type explicitly but a specialization of an inline trait
        # is the inferred type, the error cursor can point to somewhere very unexpected as the type
        # does not appear in the source code. Probably need to change some spans and coords in other places as well.
        traitSymbol =
            newNormalizedClassSymbol(
                specialization.symbol.owner.enclosingPackageClass,
                specialization.newSpecializedTraitName,
                Flags.Synthetic | Flags.Trait | Flags.Inline,
                parents,
                tm(specialization.symbol.asClass.classInfo.selfType),
                specialization.symbol.privateWithin,
                spanCoord(specialization.span),
                specialization.symbol.compilationUnitInfo
            )

        buildTypeParameters(traitSymbol, specialization)
        traitSymbol.entered

    private def buildInterfaceTraitTree(specialization: Specialization, interfaceSymbol: ClassSymbol)(using Context) =
        init = newConstructor(interfaceSymbol, EmptyFlags, Nil, Nil, coord = spanCoord(specialization.span))
        fixConstructor(init, interfaceSymbol)
        ClassDef(interfaceSymbol, DefDef(init.entered), Nil).withSpan(specialization.span)

    #[ Fix constructor so that it:
        1) Has correct generic type parameters
        2) Returns the correct type corresponding to those type parameters applied
        3) Has correct parameter names corresponding to targetParamNames ]#
    private def fixConstructor(init: Symbol, cls: ClassSymbol, params: List[List[TermName]] = Nil)(using Context) =
        rt = cls.typeRef.appliedTo(cls.typeParams.map(_.typeRef))

        def resultType(tpe: Type, params: List[List[TermName]]): Option[Type] =
            match tpe:
            case MethodType(paramNames) as mt:
                match params:
                case head :: tail:
                    Some(mt.derivedLambdaType(head, mt.paramInfos, resultType(mt.resultType, tail).getOrElse(rt)))
                case Nil:
                    Some:
                        mt.derivedLambdaType(paramNames, mt.paramInfos, resultType(mt.resultType, params).getOrElse(rt))
            case (pt: PolyType):
                Some(pt.derivedLambdaType(pt.paramNames, pt.paramInfos, resultType(pt.resType, params).get))
            case _: `None`

        init.info := resultType(init.info, params).get
        init.info := PolyType.fromParams(init.owner.typeParams, init.info)

    private def buildTypeParameters(owner: ClassSymbol, specialization: Specialization)(using Context) =
        tps =
            newTypeParams(
                owner,
                specialization.unspecializedTypeParams.map(_.typeSymbol.name.asTypeName),
                EmptyFlags,
                targets => targets.map(t => specialization.symbol.typeParams.find(_.name == t.name).get.info.bounds)
            )

        tps.foreach(owner.enter(_, EmptyScope))
        # Replace old type parameters that were copied from original trait with new ones
        # inside the parents of the new trait
        val tpMap: Map[Type, Type] = specialization.unspecializedTypeParams.zip(tps.map(_.typeRef)).toMap

        freshTypeVarMap =
            new TypeMap:
                def apply(t: Type) = tpMap.applyOrElse(t, mapOver)

        def mapSelfType(st: Type | Symbol): Type | Symbol =
            match st:
            case (sym: Symbol): sym.copy(info = freshTypeVarMap(sym.info))
            case (tpe: Type): freshTypeVarMap(tpe)

        owner.info :=
            ClassInfo(
                owner.owner.thisType,
                owner,
                owner.info.parents.map(freshTypeVarMap(_)),
                owner.info.decls,
                mapSelfType(owner.classInfo.selfInfo)
            )

    # Order is depended on in Erasure::typedClassDef and TypeErasure:eraseParent
    private def getImplementationClassParents(specialization: Specialization, owner: Option[ClassSymbol])(using Context) =
        # Set using old unspecializedTypeParams and replace after.
        specializedTrait = owner.map(_.typeRef.appliedTo(specialization.unspecializedTypeParams))

        originalTraitSpecializedParent =
            AppliedType(
                specialization.symbol.typeRef,
                specialization.mapTypeArguments(tpe => specializationOf(tpe), specialization.unspecializedTypeParams)
            )

        (defn.ObjectType, specializedTrait, originalTraitSpecializedParent)

    private def newImplementationClass(specialization: Specialization, owner: Option[ClassSymbol])(using Context) =
        val (objectParent, traitSpParent, originalTraitSpecializedParent) =
            getImplementationClassParents(specialization, owner)

        parents =
            if traitSpParent.nonEmpty: List(objectParent, traitSpParent.get, originalTraitSpecializedParent)
            else: List(objectParent, originalTraitSpecializedParent)

        newImplementationClassSymbol =
            newNormalizedClassSymbol(
                specialization.symbol.owner.enclosingPackageClass,
                specialization.newImplementationClassName,
                Flags.Synthetic,
                parents,
                NoType,
                specialization.symbol.privateWithin,
                spanCoord(specialization.span),
                specialization.symbol.compilationUnitInfo
            )

        specialization.symbol.addAnnotation:
            Annotation.Child(newImplementationClassSymbol, newImplementationClassSymbol.span.startPos)
        buildTypeParameters(newImplementationClassSymbol, specialization)
        newImplementationClassSymbol.entered

    # intefaceSymbol: None if no interface; this only happens with the fully non-specialized $impl$ (raw) case
    private def buildImplementationClassTree(specialization: Specialization, interface: Option[ClassSymbol], cls: ClassSymbol)(using Context) =
        val (objectParent, traitSpParent_, originalTraitSpecializedParent_) =
            getImplementationClassParents(specialization, interface)

        #[ Apply Type Param Fix ]#
        val tpMap: Map[Type, Type] =
            specialization.unspecializedTypeParams.zip(cls.typeParams.map(_.typeRef)).toMap

        freshTypeVarMap =
            new TypeMap:
                def apply(t: Type) = tpMap.applyOrElse(t, mapOver)

        traitSpParent = traitSpParent_.map(tp => freshTypeVarMap(tp))
        originalTraitSpecializedParent = freshTypeVarMap(originalTraitSpecializedParent_)
        init = newConstructor(cls, EmptyFlags, Nil, Nil, coord = spanCoord(specialization.span))

        typeMap =
            new TypeMap:
                override def apply(t: Type) =
                    specialization.specializedConstructorParamToArgumentTypeMap.applyOrElse(t, mapOver)

        #[ Create constructor and setup constructor type ]#
        nonTypeParams = specialization.symbol.primaryConstructor.rawParamss.tail
        oldTypeParams = specialization.unspecializedConstructorParams

        initTypeParams =
            cls.typeParams.map: sym =>
                sym.copy(owner = init, flags = (sym.flags &~ (Flags.Private | Flags.Deferred)))

        # We need to map the parameter names to avoid a name clash with val params from parents
        # (see tests/pos/specialized-trait-val-parameter.scala)
        valueParams =
            nonTypeParams `map` local:
                symbols =>
                    symbols `map` local:
                        param => param.copy(
                            owner = init,
                            info = typeMap(param.info).substSym(oldTypeParams, initTypeParams),
                            name = param.name.expandedName(cls)
                        )

        initTypeParams.foreach(_.entered)
        init.setParamss(initTypeParams :: valueParams)
        # Type Arg if specialized; otherwise we want our type param.
        init.info :=
            specialization.symbol.primaryConstructor.info.appliedTo:
                specialization.constructorTypeParams `map` local:
                    param => specialization.specializedConstructorParamToArgumentTypeMap.applyOrElse(
                        param,
                        _.subst(oldTypeParams, cls.typeParams.map(_.typeRef))
                    )
        fixConstructor(init, cls, valueParams.map(_.map(_.name.asTermName)))

        #[ Build param accessors ]#
        paramAccessorss =
            valueParams.map: params =>
                params `map` local:
                    sym => sym.copy(
                        owner = cls,
                        flags = (sym.flags | Flags.LocalParamAccessor) &~ Flags.Param,
                        info = sym.info.subst(initTypeParams, cls.typeParams.map(_.typeRef))
                    )

        paramAccessorss.foreach(_.foreach(cls.enter(_)))
        #[ Build class def tree ]#
        newParamss = paramAccessorss.nestedMap(ref(_))
        newParams1 = if (newParamss.length == 1): newParamss ++ List(List()) else: newParamss

        #[ Re-expand varargs parameters from Seq[T] to *T for passing into parent constructor ]#
        newParams2 =
            newParams1.nestedMap: param =>
                if param.symbol.info.hasAnnotation(defn.RepeatedAnnot): ctx.typer.seqToRepeated(param) else: param

        opTree = New(objectParent, objectParent.classSymbol.primaryConstructor.asTerm, Nil)
        tspTree = traitSpParent.map(tsp => New(tsp, tsp.classSymbol.primaryConstructor.asTerm, Nil))

        opSpTree =
            New(originalTraitSpecializedParent.typeConstructor).select(TermRef(originalTraitSpecializedParent.typeConstructor, specialization.symbol.primaryConstructor.asTerm)).appliedToTypes(originalTraitSpecializedParent.argTypes).appliedToArgss:
                newParams2

        ClassDefWithParents(cls, DefDef(init.asTerm.entered), if tspTree.nonEmpty: List(opTree, tspTree.get, opSpTree) else: List(opTree, opSpTree), paramAccessorss.flatMap(syms => syms.map(sym => tpd.ValDef(sym.asTerm)))).withSpan:
            specialization.span

    # Returns (new stmts including original, new symbols including original)
    private def transformStatements(stats1: List[Tree], cache: SpecializationCache)(using Context): List[Tree] =
        inlineSpecializedMethods =
            new TreeMapWithPreciseStatContexts:
                override def transform(tree: Tree)(using Context): Tree =
                    match tree:
                    case MethodSpecialization(methSpec) if methSpec.isSpecialized or methSpec.isFullySpecializedToTopClassesOrNothing:
                        inlinedTree = Inlines.inlineCall(tree)(using specializedTraitCtx)
                        super.transform(inlinedTree)
                    case tree: super.transform(tree)

        stats = inlineSpecializedMethods.transform(stats1)
        localCache = SpecializationCache(Some(cache))
        collectReferencedSpecializations(stats, localCache)
        generatedTraitStats = localCache.getInterfaceSymbols.toList.map(buildInterfaceTraitTree)
        generatedClassStats = localCache.getImplementationSymbols.toList.map(buildImplementationClassTree)
        cache.mergeFrom(localCache)

        generatedTraitStats1 =
            generatedTraitStats.map:
                case (tree: TypeDef):
                    assert(tree.symbol.isInlineTrait)

                    inlined =
                        witness val given_Context: Context = specializedTraitCtx
                        Inlines.inlineParentInlineTraits(Inlines.checkAndTransformInlineTrait(tree))

                    # Inlined body may contain references to inline traits that need to be inlined as well
                    # See tests/neg/specialized-trait-inlining-causes-implementation-required-loop-bad-manual.scala
                    # specializeInlineTraits is responsible for inlining into D because it's not $sp$ or $impl$
                    # Because this code is synthetic we won't run the phase on this code as part of the usual
                    # megaphase transform so we need to do it manually.
                    newInlineCtx =
                        specializedTraitCtx.fresh.setInlineTraitState:
                            specializedTraitCtx.inlineTraitState.copyInPhase(InlineTraitState.InlineContext.InlineTraits)

                    transformFollowing(inlined)(using newInlineCtx)

        generatedClassStats1 =
            generatedClassStats.map:
                case (tree: TypeDef):
                    inlined = Inlines.inlineParentInlineTraits(tree)(using specializedTraitCtx)

                    newInlineCtx =
                        ctx.fresh.setInlineTraitState:
                            ctx.inlineTraitState.copyInPhase(InlineTraitState.InlineContext.InlineTraits)

                    transformFollowing(inlined)(using newInlineCtx)

        val (generatedTraitStatsFinal, generatedClassStatsFinal) =
            if (generatedTraitStats1.isEmpty and generatedClassStats1.isEmpty):
                (generatedTraitStats1, generatedClassStats1)
            else:
                generatedTraitStats2 = transformStatements(generatedTraitStats1, cache)
                generatedClassStats2 = transformStatements(generatedClassStats1, cache)
                (generatedTraitStats2, generatedClassStats2)
        # Since the only change we make to stats1 => stats is inlining we could arguably "undo"
        # the inlining and then redo it at the "correct" point later -  so we don't actually modify
        # the tree in that way here. Then we would only be generating new class and trait stats and
        # we wouldn't need a transform statements method at all
        # (just a "generateInlineTraitsInterfaceAndImplementation" or something),
        # but not sure if that's worth doing (it would be throwing away work).
        (generatedTraitStatsFinal ++ generatedClassStatsFinal ++ stats)

    private def specializedTraitCtx(using Context): Context =
        ctx.fresh.setInlineTraitState:
            ctx.inlineTraitState.copyInPhase(InlineTraitState.InlineContext.SpecializedTraits)

    private val specializedTraitCache = new SpecializationCache

    # TODO: I reckon to get the best miniphase style processing we can do everything except
    # outputting the final $impl$ / $sp$ classes in the normal miniphase methods.
    # i.e. instead of folding with transformStatements
    # (which is odd now that we don't actually transform anything except creating the new specializations)
    # we have all of the cases for collecting specialized references in ordinary transformMethods or prepare methods and
    # then we just spit out the final classes in this transformUnit function.
    # As long as we remember to call transformFollowing on the synthetic classes (which we do) then
    # we should be composable in the way that we want to be.
    override open def transformUnit(tree: Tree)(using Context): Tree =
        if not ctx.compilationUnit.hasSpecializations: tree
        else:
            match tree:
            case PackageDef(pid, stats) as pkg:
                grouped =
                    transformStatements(stats, specializedTraitCache).groupBy(tree => tree.symbol.enclosingPackageClass)

                # We need to copy the existing package so we don't lose any attachments
                # e.g. attachments used to calculate Wunused
                cpy.PackageDef(pkg)(Ident(defn.EmptyPackageVal.namedType), grouped.getOrElse(defn.RootClass, List()) ::: grouped.getOrElse(defn.EmptyPackageClass, List()) ::: grouped.toList.filter((pk, stmts) => pk != defn.RootClass and pk != defn.EmptyPackageClass).map((pkg, stmts) => tpd.PackageDef(Ident(pkg.sourceModule.namedType), stmts))).withType:
                    defn.EmptyPackageVal.namedType
            case t: t

    open def addInterface(spec: Specialization, cache: SpecializationCache)(using Context): Unit =
        if not cache.contains(CacheKind.Interface, spec):
            sym = newInterfaceTrait(spec, cache)
            cache.add(CacheKind.Interface, spec, sym)

    open def addErasedImplementation(spec: Specialization, cache: SpecializationCache)(using Context): Unit =
        erased =
            Specialization(
                spec.symbol,
                spec.mapTypeArguments(_ => defn.AnyClass.typeRef, spec.unspecializedTypeArgs),
                spec.span
            )

        if not cache.contains(CacheKind.Implementation, erased):
            cls = newImplementationClass(erased, cache.get((CacheKind.Interface, erased)))
            cache.add(CacheKind.Implementation, erased, cls)

    open def addInterfaceAndImplementation(spec: Specialization, cache: SpecializationCache)(using Context): Unit =
        if not cache.contains(CacheKind.Implementation, spec):
            addInterface(spec, cache)
            cls = newImplementationClass(spec, cache.get(CacheKind.Interface, spec))
            cache.add(CacheKind.Implementation, spec, cls)

    private def collectReferencedSpecializations(stats: List[Tree], cache: SpecializationCache)(using Context): Unit =
        new TreeTraverser:
            override def traverse(tree: Tree)(using Context): Unit =
                match tree:
                case TypeDef(name, tmpl: Template) as tdef if tdef.symbol.isSpecializedTrait:
                    if not tdef.symbol.isStatic:
                        # The approach we use for flattening makes this quite tricky:
                        # see e.g. tests/neg/specialized-trait-scoped-inside-object-deep-nesting.scala.
                        # In theory can scan the tree to find where to put the generated traits instead,
                        # but this still doesn't work cross-CU, so for now we ban.
                        report.error(
                            "\n                  Specialized traits may not be defined inside classes or traits \n                  this would make them path-dependent which is not currently supported); \n                  They may be defined inside objects.\n                ",
                            tdef.symbol.srcPos
                        )
                    tdef.symbol.typeParams.foreach: param =>
                        isVariant =
                            param.paramVariance.isOneOf(Flags.Contravariant | Flags.Covariant)
                            and Specialization.classSpecializedTypeParams(tdef.symbol).exists(tpe => tpe.typeSymbol == param)

                        if isVariant: report.warning(VarianceInSpecializedTraitsLimitation(), param.srcPos)
                    traverseChildren(tdef)
                case Typed(Apply(Select(New(anon), ctor), List()), tpt: TypeTree) as tree if anon.symbol.isAnonymousClass:
                    match (tpt.tpe, tpt.span):
                    case Specialization(spec) if spec.isFullySpecializedToTopClassesOrNothing:
                        # We never inline into anonymous class instances (avoids cycles in inline trait inlining),
                        # so all anonymous class instances must have a non-anonymous class final representation as an $impl$ class.
                        addErasedImplementation(spec, cache)
                    case Specialization(spec) if spec.isSpecialized: addInterfaceAndImplementation(spec, cache)
                    case _: ()
                    traverseChildren(tree)
                case Specialization(specialization) as tree:
                    if (specialization.hasSpecializedParams):
                        # Block Vec[?] and similar
                        specialization.specializedTypeArgs.filter:
                            case (_: WildcardType): True
                            case (_: RealTypeBounds): True
                            case tpe: False
                        `foreach` local:
                            tpe => report.error(
                                "Wildcard types may not be substituted for Specialized type parameters.",
                                ctx.source.atSpan(specialization.span)
                            )
                    if (specialization.isSpecialized): addInterface(specialization, cache)
                    else:
                        # Check foo[S: Specialized] <= Vec[S: Specialized]
                        # For each type we are using in a Specialized position
                        # Find all type params within that type that are not marked as Specialized so we can error
                        specialization.specializedTypeArgs `flatMap` local:
                            arg =>
                                arg.widen.dealias.namedPartsWith: part =>
                                    def hasCorrectlyMarkedTypeParam: Boolean =
                                        owner =
                                            if part.typeSymbol.owner.isClass: part.typeSymbol.owner.primaryConstructor
                                            else: part.typeSymbol.owner

                                        owner.paramSymss.flatten.exists: sym =>
                                            match sym.info:
                                            case SpecializedEvidence(tpeArg):
                                                tpeArg.typeSymbol.isTypeParam and tpeArg.typeSymbol.name == part.name
                                            case _: False

                                    part.typeSymbol.isTypeParam and not hasCorrectlyMarkedTypeParam
                        `foreach` local:
                            tpe =>
                                if tpe.denot.symbol.srcPos.span.exists:
                                    report.error(
                                        s"{tpe.typeSymbol} used in a Specialized position, so it must be marked as Specialized at its definition.",
                                        tpe.denot.symbol.srcPos
                                    )
                    traverseChildren(tree)
                case Apply(_, _) as app:
                    match tpd.methPart(app):  # class / object Bar extends Foo[Int](params)
                    case Select(New(tpt), init) as fun if fun.symbol.isConstructor:
                        match tpd.allArgss(tree):
                        case typeArgs :: valueArgss:
                            spec = Specialization(fun.symbol.owner, typeArgs.map(_.tpe), app.span)
                            if spec.isSpecialized: addInterface(spec, cache)
                        case _: ()
                    case _: ()
                    traverseChildren(app)
                case _: traverseChildren(tree)
        .apply((), stats)
end DesugarSpecializedTraits

object DesugarSpecializedTraits:
    val name: String = "desugarSpecializedTraits"

    val description: String =
        "\n    Identifies traits having type parameters that have the Specialized annotation and generates corresponding specialized versions\n    "
    # Replacement with specialized versions occurs in erasure.

    def isTopClass(s: Symbol)(using Context): Boolean =
        (s `eq` defn.AnyClass) or (s `eq` defn.AnyValClass) or (s `eq` defn.ObjectClass)
        or (s `eq` defn.AnyRefAlias)

    def isTopClassOrNothing(s: Symbol)(using Context): Boolean =
        (s `eq` defn.NothingClass) or isTopClass(s)

    def specializationOf(tp: Type)(using Context): Type =
        if (tp.isInstanceOf[ErrorType]): return defn.ObjectClass.typeRef

        def isSimpleClassType(s: Symbol): Boolean =
            s.isClass and not s.`is`(Flags.Trait) and s.typeParams.isEmpty and s.isStatic

        def isSelfOrParentTopType(s: Symbol): Boolean =
            isTopClassOrNothing(s) or isTopClassOrNothing(s.asClass.superClass)

        match tp.baseClasses.find(c => isSimpleClassType(c) and isSelfOrParentTopType(c)):
        case `None`: ErrorType(em"Missing specialization type for {tp}")
        case Some(tpe): tpe.typeRef

    def isSameErasureBucket(tp1: Type, tp2: Type)(using Context): Boolean =
        sp1 = specializationOf(tp1)
        sp2 = specializationOf(tp2)
        (sp1 `eq` sp2) or isTopClassOrNothing(tp1.classSymbol) and isTopClassOrNothing(tp2.classSymbol)
end DesugarSpecializedTraits

#[
  Stores the specializations we have found in the program and the symbols for the interface traits and implementation classes
  that will replace them. We generate these symbols when we enter the specializations into the cache, via the functions
  we store in genInterfaceSymbol and genImplementationSymbol.

  Model: Contains two levels:
           - interface/implementation symbols we have found since the last installNewInterface/ImplementationSymbols call
            (i.e. typically on this iteration) ("new")
           - Those we found prior to that call, that were thus installed by it or previously

  Invariant: (newImplementationSymbols ∪ implementationSymbols) ⊆ (interfaceSymbols ∪ newInterfaceSymbols) except
  for the "erased" implementationsclass Foo$impl which correspond to the ordinary erased interface Foo which is not stored.
]#
object SpecializationCache:
    enum CacheKind:
        case Interface
        case Implementation

    type Key = (CacheKind, Specialization)
    type SymbolMap = Map[Key, ClassSymbol]

open class SpecializationCache(private val parent: Option[SpecializationCache] = `None`):
    from .SpecializationCache import *
    from .CacheKind import *
    private var symbols: SpecializationCache.SymbolMap := Map.empty

    open def getInterfaceSymbols: List[(Specialization, ClassSymbol)] =
        symbols.toList.flatMap:
            case ((Interface, s), cls): Some((s, cls))
            case _: `None`

    open def getImplementationSymbols: List[(Specialization, Option[ClassSymbol], ClassSymbol)] =
        symbols.flatMap:
            case ((Implementation, k), v): Some((k, get(Interface, k), v))
            case _: `None`
        .toList

    open def get(kind: CacheKind, spec: Specialization): Option[ClassSymbol] = get((kind, spec))
    open def get(key: Key): Option[ClassSymbol] = symbols.get(key).orElse(parent.flatMap(_.get(key)))
    open def add(kind: CacheKind, spec: Specialization, cls: ClassSymbol): Unit = add((kind, spec), cls)
    open def add(key: Key, cls: ClassSymbol): Unit = symbols += (key, cls)
    open def contains(kind: CacheKind, spec: Specialization): Boolean = contains((kind, spec))
    open def contains(key: Key): Boolean = symbols.contains(key) or parent.exists(_.contains(key))
    open def mergeFrom(child: SpecializationCache) = symbols := symbols ++ child.symbols
end SpecializationCache

#[ Represents an application traitSymbol[typeArguments] ]#
open class Specialization(open val symbol: Symbol, open val args: List[Type], open val span: Span)(using Context):
    private val paramToArgList = symbol.typeParams.map(_.typeRef).zip(args)
    # Type parameters marked with Specialized
    open val specializedTypeParams: List[Type] = Specialization.classSpecializedTypeParams(symbol)

    # Type parameters not marked with Specialized
    open val unspecializedTypeParams: List[Type] =
        paramToArgList.filterNot((tParam, tArg) => specializedTypeParams.exists(_ =:= tParam)).map(_._1)

    # Type arguments provided to parameters that are marked with Specialized at their definition
    open val specializedTypeArgs: List[Type] =
        paramToArgList.filter((tParam, tArg) => specializedTypeParams.exists(_ =:= tParam)).map(_._2)

    # Type arguments provided to parameters that are not marked with Specialized at their definition
    open val unspecializedTypeArgs: List[Type] =
        paramToArgList.filterNot((tParam, tArg) => specializedTypeParams.exists(_ =:= tParam)).map(_._2)

    open val specializedTypeParamsToTypeArgumentsMap: Map[Type, Type] =
        paramToArgList.toMap.filter((k, v) => specializedTypeParams.exists(_ =:= k)).map:
            case (param, arg): (param, specializationOf(arg))

    open val specialization: List[Type] =
        symbol.typeParams.map(_.typeRef).map: param =>
            specializedTypeParamsToTypeArgumentsMap.applyOrElse(param, _ => param)

    open val hasSpecializedParams: Boolean = specializedTypeParams.nonEmpty

    open def constructorTypeParams: List[Type] =
        symbol.primaryConstructor.rawParamss.head.map(_.typeRef)

    open def unspecializedConstructorParams: List[Symbol] =
        symbol.primaryConstructor.rawParamss.head.zip(symbol.typeParams).filterNot((constrParam, typeParam) => specializedTypeParams.exists(_ =:= typeParam.typeRef)).map: (constrParam, typeParam) =>
            constrParam

    open def specializedConstructorParamToArgumentTypeMap: Map[Type, Type] =
        symbol.primaryConstructor.rawParamss.head.map(_.typeRef).zip(paramToArgList).filter((constrParam, paramArg) => specializedTypeParams.exists(_ =:= paramArg._1)).map((constrParam, paramArg) => (constrParam, specializationOf(paramArg._2))).toMap

    open def mapTypeArguments(specialize: Type => Type, nonspecialized: List[Type]): List[Type] =
        val (result, _) =
            paramToArgList.foldLeft(Vector.empty[Type], nonspecialized):
                case ((accumulator, defaults), (param, arg)):
                    if specializedTypeParams.exists(_ =:= param): (accumulator :+ specialize(arg), defaults)
                    else:
                        match defaults:
                        case head :: next: (accumulator :+ head, next)
                        case Nil: (accumulator, Nil)
        result.toList

    #[ If inline trait Foo[T: Specialized] has a method taking another Foo[T] there's no point specializing the reference
       since the resulting sp$T$ would be the same as the starting trait. Also A[Object] specializes to A. ]#
    open def isSpecialized: Boolean =
        hasSpecializedParams
        and specializedTypeArgs.forall(tpe => not isTopClassOrNothing(specializationOf(tpe).classSymbol))

    # Only works before erasure.
    open def isFullySpecialized: Boolean =
        not specializedTypeArgs.exists(_.existsPart(part => (part.typeSymbol.isTypeParam)))

    open def isFullySpecializedToTopClassesOrNothing: Boolean =
        hasSpecializedParams and isFullySpecialized
        and specializedTypeArgs.forall(tpe => isTopClassOrNothing(specializationOf(tpe).classSymbol))

    # TODO: Do we want to compress this more by adopting e.g. specializedTypeNames from scala 2?
    # Using the exact Scala 2 naming scheme might be tricky since we currently check if "$$sp$" is contained within
    # the name in order to figure out if it is a Scala 3 specialization specialized trait interface,
    # therefore we need to avoid name conflicts.
    # However we could keep our existing scheme but use Scala 2 specialization naming scheme for the typenames
    # after the separator e.g. I instead of scala.Int.
    # That is probably worth doing from a compression standpoint.
    # Alternatively to avoid the conflict we can create our own  NameKind for scala 3 specialized names and
    # then use the presence of that to determine if a symbol comes from scala 3 specialization.
    open def canonicalName(tp: Type)(using Context): String =
        match tp.dealias:
        case AppliedType(tycon, args): canonicalName(tycon) + args.map(canonicalName).mkString("$_$")
        case other: other.typeSymbol.fullName.toString.replace(c'.', c'$')

    open def getTypeMap(using Context) =
        new TypeMap:
            override def apply(tp: Type): Type =
                specializedTypeParamsToTypeArgumentsMap.applyOrElse(tp, mapOver)

    open def generateName(suffix: String)(using Context) =
        className = (symbol.name ++ suffix ++ "$").asTypeName

        args =
            specializedTypeArgs.map(tpe => canonicalName(specializationOf(tpe))).mkString:
                str.SPECIALIZED_TRAIT_TYPE_SEP

        name = className ++ args
        if symbol.owner.`is`(Flags.Package): name
        else: FlatName(symbol.owner.flatName.toTermName, name.toTermName).toSimpleName.toTypeName

    open def newImplementationClassName(using Context): TypeName =
        if isFullySpecializedToTopClassesOrNothing:
            (symbol.name ++ str.SPECIALIZED_TRAIT_IMPL_SUFFIX).asTypeName
        else: generateName(str.SPECIALIZED_TRAIT_IMPL_SUFFIX)

    open def newSpecializedTraitName(using Context): TypeName =
        generateName(str.SPECIALIZED_TRAIT_SUFFIX)

    # We only care about the specialized arguments for equality;
    # a specialization of Vec[A: Specialized, B] with B = Int and one with B = String
    # can be considered to be the same as they use the same specialized trait
    override open def equals(obj: Any): Boolean =
        match obj:
        case (obj: Specialization):
            obj.symbol == symbol
            and specializedTypeArgs.zip(obj.specializedTypeArgs).forall((a1, a2) => specializationOf(a1) == specializationOf(a2))
        case _: False

    override open def hashCode(): Int =
        (symbol, specializedTypeArgs.map(tpe => specializationOf(tpe))).hashCode()

    override open def toString(): String = s"Specialization({symbol}, {args}, {span})"
end Specialization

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

object SpecializedEvidence:
    def unapply(tpe: Type)(using Context): Option[Type] =
        match tpe:
        case AppliedType(tycon, List(tpeArg)) if (tycon =:= ctx.definitions.SpecializedClass.typeRef and tpeArg.typeSymbol.isTypeParam):
            Some(tpeArg)
        case _: `None`

object Specialization:
    def unapply(typeSpan: (Type, Span))(using Context): Option[Specialization] =
        match typeSpan:
        case (AppliedType(tycon: Type, args: List[Type]), span) if isSpecializationCandidate(tycon.typeSymbol):
            Some(Specialization(tycon.typeSymbol, args, span))
        case _: `None`

    def unapply(tpt: Tree)(using Context): Option[Specialization] =
        match tpt:
        case (tpt: AppliedTypeTree): Specialization.unapply(tpt.tpe, tpt.span)
        case (t: TypeTree): Specialization.unapply(t.tpe, t.span)
        case _: `None`

    def unapply(tpe: Type)(using Context): Option[Specialization] = unapply(tpe, NoSpan)

    def classSpecializedTypeParams(classSym: Symbol)(using Context): List[Type] =
        if not classSym.isClass or classSym.`is`(Flags.JavaDefined): List.empty
        else:
            classSym.unforcedDecls.implicitDecls.collect: _ =>
                match _.info:
                case SpecializedEvidence(typeVar): typeVar

    def methodSpecializedTypeParams(methodSym: Symbol)(using Context): List[Type] =
        methodSym.paramSymss.flatten.collect: denot =>
            match denot.info:
            case SpecializedEvidence(typeVar): typeVar

    def anonymousClassIsSpecialized(tree: Tree)(using Context) =
        match tree:
        case TypeDef(anon, Template(_, parentCalls: List[Tree], _, _)):
            match parentCalls:
            case _ :+ Apply(Apply(t, ctorArgs), ev):
                #[ extends Object, parents of spec trait, spec trait ]# Specialization.unapply(t.tpe.resultType.resultType, t.span).map(_.hasSpecializedParams).nonEmpty
            case _: False
        case _: False

    def isSpecializationCandidate(sym: Symbol)(using Context) =
        isSpecializedTrait(sym) or isSpecializedTrait(sym.info.firstParent.typeSymbol)

    def isSpecializedTrait(sym: Symbol)(using Context) =
        sym.isClass and sym.isAllOf(InlineTrait) and classSpecializedTypeParams(sym).nonEmpty

    def isSpecializedMethod(sym: Symbol)(using Context) =
        not sym.`is`(Flags.JavaDefined) and sym.isAllOf(InlineMethod)
        and methodSpecializedTypeParams(sym).nonEmpty

    def traitParamIsSpecialized(traitSym: Symbol, tParam: Symbol)(using Context) =
        classSpecializedTypeParams(traitSym).exists(tp => tp.typeSymbol `eq` tParam)
end Specialization

object MethodSpecialization:
    def unapply(tree: Tree)(using Context) =
        match tree:
        case (app: Apply):
            methSym = tpd.methPart(app).symbol
            if methSym.`is`(Flags.Method): Some(MethodSpecialization(methSym, tpd.typeArgss(app))) else: `None`
        case _: `None`
end MethodSpecialization

open class AnonymousClassInstance(open val srcPos: SrcPos, open val symbol: Symbol, open val body: List[Tree], open val parentCalls: List[Tree], open val ctor: Name, open val typeTree: TypeTree)

object AnonymousClassInstance:
    def unapply(tree: Tree)(using Context) =
        match tree:
        case Block(List(TypeDef(anon, Template(_, parentCalls: List[Tree], _, _) as tmpl) as an), Typed(Apply(Select(New(anon1), ctor), _), t: TypeTree)) if anon1.symbol.isAnonymousClass and (anon1.symbol `eq` an.symbol):
            Some(AnonymousClassInstance(an.srcPos, an.symbol, tmpl.body, parentCalls, ctor, t))
        # Coverage testing creates this extra case
        case Block(List(TypeDef(anon, Template(_, parentCalls: List[Tree], _, _) as tmpl) as an), Typed(Block(bindings, Apply(Select(New(anon1), ctor), _)), t: TypeTree)) if anon1.symbol.isAnonymousClass and (anon1.symbol `eq` an.symbol):
            Some(AnonymousClassInstance(an.srcPos, an.symbol, tmpl.body, parentCalls, ctor, t))
        case _: `None`
end AnonymousClassInstance
