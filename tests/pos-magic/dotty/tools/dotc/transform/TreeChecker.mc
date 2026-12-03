# package dotty.tools
# package dotc
# package transform
from .config.Printers import checks as printer
from .core.Names import Name
from .core.DenotTransformers import *
from .core.SymDenotations import *
from .core.Contexts import *
from .core.Symbols import *
from .core.Types import *
from .core.Flags import *
from .core.StdNames import *
from .core.NameKinds import DocArtifactName, OuterSelectName
from .core.Decorators import *
from .core.Phases import *
from .core import Mode
from .typer import *
from .reporting import *
from .reporting.messages import TypeMismatch
from .ast.Trees import *
from .ast import tpd, untpd
from .util.Chars import *
from .collection import mutable
from .ProtoTypes import *
from .staging import StagingLevel
from .inlines.Inlines import inInlineMethod
from .cc import RetainingAnnotation
from scala.annotation import nowarn

open class TreeChecker extends Phase, SymTransformer:
    """ Run by -Ycheck option after a given phase, this class retypes all syntax trees
        and verifies that the type of each tree node so obtained conforms to the type found in the tree node.
        It also performs the following checks:

         - The owner of each definition is the same as the owner of the current typing context.
         - Ident nodes do not refer to a denotation that would need a select to be accessible
           (see tpd.needsSelect).
         - After typer, identifiers and select nodes refer to terms only (all types should be
           represented as TypeTrees then).
    """
    from .ast.tpd import *
    from .TreeChecker import *
    private val seenClasses = collection.mutable.Map.empty[String, Symbol]
    private val seenModuleVals = collection.mutable.Map.empty[String, Symbol]
    open val NoSuperClassFlags: FlagSet = Trait | Package

    open def testDuplicate(sym: Symbol, registry: mutable.Map[String, Symbol], typ: String)(using Context): Unit =
        name = sym.javaClassName
        isDuplicate = self.flatClasses and registry.contains(name)
        # Allow users to define a class "java" even on the JVM
        assert(not isDuplicate or name == "java", s"{typ} defined twice {sym} {sym.id} {registry(name).id}")
        registry(name) := sym

    open def checkCompanion(symd: SymDenotation)(using Context): Unit =
        cur = symd.linkedClass
        prev = atPhase(ctx.phase.prev)(symd.symbol.linkedClass)
        if (prev.exists):
            assert(cur.exists or prev.`is`(PhantomSymbol), i"companion disappeared from {symd}")

    open def transformSym(symd: SymDenotation)(using Context): SymDenotation =
        sym = symd.symbol
        if (sym.isClass and not sym.isAbsent()):
            validSuperclass =
                sym.isPrimitiveValueClass or defn.syntheticCoreClasses.contains(sym) or (sym `eq` defn.ObjectClass) or sym.isOneOf(NoSuperClassFlags) or (sym.asClass.superClass.exists)
                or sym.isRefinementClass

            assert(validSuperclass, i"{sym} has no superclass set")
            # Multiple references to specialized traits will specialize multiple times, but they lead to the same
            # interface and implementation classes every time, so we can allow duplicates and pick one arbitrarily.
            if not (sym.isSpecializedTraitInterface or sym.isSpecializedTraitImplementationClass):
                testDuplicate(sym, seenClasses, "class")

        badDeferredAndPrivate =
            sym.`is`(Method) and sym.`is`(Deferred) and sym.`is`(Private) and not sym.hasAnnotation(defn.NativeAnnot)
            and not sym.isEffectivelyErased

        assert(not badDeferredAndPrivate, i"{sym} is both Deferred and Private")
        for fc in antagonisticFlags:
            assert(
                not fc.violatedBy(sym),
                i"{sym} carries antagonistic flags {fc.conflict.flagsString} after {ctx.phase.prev}: {fc.explain}\n           |flags = {symd.flagsString}"
            )
        checkCompanion(symd)
        # Signatures are used to disambiguate overloads and need to stay stable
        # until erasure, see the comment above `Compiler#phases`.
        if (ctx.phaseId <= erasurePhase.id):
            initial = symd.initial
            assert(
                symd == initial or symd.signature == initial.signature,
                i"Signature of {sym} in {sym.ownersIterator.toList}%, % changed at phase {ctx.phase.prev.megaPhase}\n           |Initial info: {initial.info}\n           |Initial sig : {initial.signature}\n           |Current info: {symd.info}\n           |Current sig : {symd.signature}"
            )
        symd

    open def phaseName: String = "Ycheck"

    #[protected]# open def run(using Context): Unit =
        if (ctx.settings.YtestPickler.value and ctx.phase.prev.isInstanceOf[Pickler]):
            report.echo:
                "Skipping Ycheck after pickling with -Ytest-pickler, the returned tree contains stale symbols"
        else if (ctx.phase.prev.isCheckable): check(ctx.base.allPhases.toIndexedSeq, ctx)

    open def check(phasesToRun: Seq[Phase], ctx: Context): Tree =
        fusedPhase = ctx.phase.prev.megaPhase(using ctx)
        report.echo(s"checking {ctx.compilationUnit} after phase {fusedPhase}")(using ctx)
        inContext(ctx):
            assert(
                ctx.typerState.constraint.domainLambdas.isEmpty,
                i"non-empty constraint at end of {fusedPhase}: {ctx.typerState.constraint}, ownedVars = {ctx.typerState.ownedVars.toList}%, %"
            )
            assertSelectWrapsNew(ctx.compilationUnit.tpdTree)
            TreeNodeChecker.traverse(ctx.compilationUnit.tpdTree)
        checkingCtx = ctx.fresh.setReporter(ctx.reporter)
        checker = inContext(ctx)(new Checker(previousPhases(phasesToRun.toList)))
        try: checker.typedExpr(ctx.compilationUnit.tpdTree)(using checkingCtx)  #TODO CHECK. Check that we are bootstrapped
        except Exception as ex:
            inContext(checkingCtx):
                println:
                    i"*** error while checking {ctx.compilationUnit} after phase {ctx.phase.prev.megaPhase(using ctx)} ***"
            raise ex

    open def assertSelectWrapsNew(tree: Tree)(using Context): Unit =
        """Checks that `New` nodes are always wrapped inside `Select` nodes."""
        acc =
            new TreeAccumulator[tpd.Tree]:
                override def apply(parent: Tree, tree: Tree)(using Context): Tree =
                    match tree:
                    case (tree: New) if not parent.isInstanceOf[tpd.Select]:
                        assert(
                            assertion = False,
                            i"`New` node must be wrapped in a `Select` of the constructor:\n  parent = {parent.show}\n  child = {tree.show}"
                        )
                    case (_: Annotated): ()
                    # Don't check inside annotations, since they're allowed to contain
                    # somewhat invalid trees.
                    case _: foldOver(tree, tree)  # replace the parent when folding over the children
                    parent  # return the old parent so that my siblings see it

        acc(tpd.EmptyTree, tree)

object TreeChecker:
    private enum Applies:
        """ Restricts a rule to term- or type-symbols; needed because their flag
            variants share carrier bits (bit 10 is `Lazy` for terms, `Trait` for types).
        """
        case Term, Type, Any

    private class FlagConflict(val conflict: FlagSet, val explain: String, val applies: Applies = Applies.Any):
        """ Flags that must never appear together on a symbol of the given kind."""
        def violatedBy(sym: Symbol)(using Context): Boolean =
            applies.matchWith:
                case Applies.Term: sym.isTerm
                case Applies.Type: sym.isType
                case Applies.Any: True
            and sym.isAllOf(conflict)

    private val antagonisticFlags: List[FlagConflict] =
        """ Flag combinations that are nonsensical at every phase. See #1329. Most
            apparent contradictions are in fact produced somewhere (capture checking
            reuses `Mutable` on methods, value classes are `abstract final`, ...), so
            validate any new entry against the full corpus under `-Ycheck:all`.
        """
        List(
            new FlagConflict(VarianceFlags, "a type parameter cannot be both covariant and contravariant", Applies.Type),
            new FlagConflict(Lazy | Label, "a symbol cannot be both a lazy value and a label", Applies.Term),
            new FlagConflict(Module | Trait, "a module cannot be a trait", Applies.Type)
        )

    def checkNoOrphans(tp0: Type, tree: untpd.Tree = untpd.EmptyTree)(using Context): Type =
        """ - Check that TypeParamRefs and MethodParams refer to an enclosing type.
            - Check that all type variables are instantiated.
        """
        new TypeMap():
            val definedBinders = new java.util.IdentityHashMap[Type, Any]
            private var inRetainingAnnot := False

            def insideRetainingAnnot[T](op: => T): T =
                saved = inRetainingAnnot
                inRetainingAnnot := True
                try: op
                finally: inRetainingAnnot := saved

            def apply(tp: Type): Type =
                match tp:
                case (tp: BindingType):
                    definedBinders.put(tp, tp)
                    mapOver(tp)
                    definedBinders.remove(tp)
                case (tp: ParamRef):
                    isValidRef = definedBinders.get(tp.binder) != None or inRetainingAnnot
                    # Inside a normal @retains annotation, the captured references could be ill-formed. See issue #19661.
                    # But this is ok since capture checking does not rely on them.
                    assert(
                        isValidRef,
                        s"orphan param: {tp.show}, hash of binder = {System.identityHashCode(tp.binder)}, tree = {tree.show}, type = {tp0}"
                    )
                case (tp: TypeVar):
                    assert(tp.isInstantiated, s"Uninstantiated type variable: {tp.show}, tree = {tree.show}")
                    apply(tp.underlying)
                case AnnotatedType(underlying, annot: RetainingAnnotation) as tp:
                    underlying1 = self(underlying)
                    annot1 = insideRetainingAnnot(annot.mapWith(self))
                    derivedAnnotatedType(tp, underlying1, annot1)
                case _: mapOver(tp)
                tp
        .apply(tp0)

    def checkParents(sym: ClassSymbol, parents: List[tpd.Tree], assertionFunc: (Boolean, String) => Unit)(using Context): Unit =
        symbolParents = sym.classInfo.parents.map(_.dealias.typeSymbol)
        treeParents = parents.map(_.tpe.dealias.typeSymbol)
        assertionFunc(
            symbolParents == treeParents,
            i"Parents of class symbol differs from the parents in the tree for {sym}\n          |\n          |Parents in symbol: {symbolParents}\n          |Parents in tree: {treeParents}\n          |".stripMargin
        )
    end checkParents

    object TreeNodeChecker extends untpd.TreeTraverser:
        """ Run some additional checks on the nodes of the trees.  Specifically:

              - TypeTree can only appear in TypeApply args, New, Typed tpt, Closure
                tpt, SeqLiteral elemtpt, ValDef tpt, DefDef tpt, and TypeDef rhs.
        """
        from .untpd import *

        def traverse(tree: Tree)(using Context) =
            match tree:
            case (t: TypeTree): assert(assertion = False, i"TypeTree not expected: {t}")
            case TypeApply(fun, _targs) as t: traverse(fun)
            case New(_tpt) as t: ()
            case Typed(expr, _tpt) as t: traverse(expr)
            case Closure(env, meth, _tpt) as t:
                traverse(env)
                traverse(meth)
            case SeqLiteral(elems, _elemtpt) as t: traverse(elems)
            case ValDef(_, _tpt, _) as t: traverse(t.rhs)
            case DefDef(_, paramss, _tpt, _) as t:
                for params in paramss: traverse(params)
                traverse(t.rhs)
            case TypeDef(_, _rhs) as t: ()
            case Template(constr, _, _self_, _) as t:
                traverse(constr)
                traverse(t.parentsOrDerived)
                traverse(_self_)
                traverse(t.body)
            case t: traverseChildren(t)
        end traverse

    private[TreeChecker] def isValidJVMName(name: Name): Boolean = name.toString.forall(isValidJVMChar)

    private[TreeChecker] def isValidJVMMethodName(name: Name): Boolean =
        name.toString.forall(isValidJVMMethodChar)

    open class Checker(phasesToCheck: Seq[Phase]) extends ReTyper:
        from .ast.tpd import *
        #[protected]# open val nowDefinedSyms = mutable.Set.empty[Symbol]
        private val patBoundSyms = mutable.Set.empty[Symbol]
        private val everDefinedSyms = MutableSymbolMap[untpd.Tree]()

        # don't check value classes after typer, as the constraint about constructors doesn't hold after transform
        override open def checkDerivedValueClass(cdef: untpd.TypeDef, clazz: Symbol, stats: List[Tree])(using Context): Unit =
            ()

        open def withDefinedSyms[T](trees: List[untpd.Tree])(op: => T)(using Context): T =
            var locally := List.empty[Symbol]
            for tree in trees:
                sym = tree.symbol
                match tree:
                case (tree: untpd.DefTree):
                    assert(isValidJVMName(sym.name.encode), s"{sym.name.debugString} name is invalid on jvm")
                    match everDefinedSyms.get(sym):
                    case Some(t):
                        if (t `ne` tree):
                            report.warning(i"symbol {sym.fullName} is defined at least twice in different parts of AST")
                    # should become an error
                    case `None`: everDefinedSyms(sym) := tree
                    assert(not nowDefinedSyms.contains(sym), i"doubly defined symbol: {sym.fullName} in {tree}")
                    if (ctx.settings.YcheckMods.value):
                        match tree:
                        case (t: untpd.MemberDef):
                            if (t.name `ne` sym.name):
                                report.warning(s"symbol {sym.fullName} name doesn't correspond to AST: {t}")
                        # todo: compare trees inside annotations
                        case _: ()
                    locally := sym :: locally
                    nowDefinedSyms += sym
                case _: ()
            res = op
            nowDefinedSyms --= locally
            res

        open def withPatSyms[T](syms: List[Symbol])(op: => T)(using Context): T =
            """ The following invariant holds:

                patBoundSyms.contains(sym) <=> sym.isPatternBound
            """
            syms.foreach: sym =>
                assert(
                    sym.isPatternBound,
                    "patBoundSyms.contains(sym) => sym.isPatternBound is broken." + i" Pattern bound symbol {sym} has incorrect flags: " + sym.flagsString + ", line " + sym.srcPos.line
                )
            patBoundSyms ++= syms
            res = op
            patBoundSyms --= syms
            res

        # used to check invariant of lambda encoding
        var nestingBlock: untpd.Block | Null := None

        private def withBlock[T](block: untpd.Block)(op: => T): T =
            outerBlock = nestingBlock
            nestingBlock := block
            res = op
            nestingBlock := outerBlock
            res

        open def assertDefined(tree: untpd.Tree)(using Context): Unit =
            if (tree.symbol.maybeOwner.isTerm):
                sym = tree.symbol
                def isAllowed = #[ constructor proxies and context bound companions are flagged at PostTyper ]# isSymWithoutDef(sym) and ctx.phase.id < postTyperPhase.id
                assert(
                    nowDefinedSyms.contains(sym) or patBoundSyms.contains(sym) or isAllowed,
                    i"undefined symbol {sym} in {sym.owner} at line " + tree.srcPos.line
                )
                if (not ctx.phase.patternTranslated):
                    assert(
                        not sym.isPatternBound or patBoundSyms.contains(sym),
                        i"sym.isPatternBound => patBoundSyms.contains(sym) is broken, sym = {sym}, line " + tree.srcPos.line
                    )

        open def assertIdentNotJavaClass(tree: Tree)(using Context): Unit =
            """ assert Java classes are not used as objects"""
            match tree:
            case (_: untpd.Ident):
                assert(not tree.symbol.isAllOf(JavaModule), "Java class can't be used as value: " + tree)
            case _: ()

        open def checkIdentNotJavaClass(tree: Tree)(using Context): Unit =
            """ check Java classes are not used as objects"""
            match tree:
            # case tree: untpd.Ident =>
            # case tree: untpd.Select =>
            # case tree: untpd.Bind =>
            case (md: ValOrDefDef):
                md.forceFields()
                assertIdentNotJavaClass(md)
            # case tree: untpd.TypeDef =>
            case Apply(fun, args):
                assertIdentNotJavaClass(fun)
                args.foreach(assertIdentNotJavaClass(_))
            # case tree: untpd.This =>
            # case tree: untpd.Literal =>
            # case tree: untpd.New =>
            case Typed(expr, _): assertIdentNotJavaClass(expr)
            case NamedArg(_, arg): assertIdentNotJavaClass(arg)
            case Assign(_, rhs): assertIdentNotJavaClass(rhs)
            case Block(stats, expr):
                stats.foreach(assertIdentNotJavaClass(_))
                assertIdentNotJavaClass(expr)
            case If(_, thenp, elsep):
                assertIdentNotJavaClass(thenp)
                assertIdentNotJavaClass(elsep)
            # case tree: untpd.Closure =>
            case Match(selector, cases):
                assertIdentNotJavaClass(selector)
                cases.foreach(caseDef => assertIdentNotJavaClass(caseDef.body))
            case Return(expr, _): assertIdentNotJavaClass(expr)
            case Try(expr, cases, finalizer):
                assertIdentNotJavaClass(expr)
                cases.foreach(caseDef => assertIdentNotJavaClass(caseDef.body))
                assertIdentNotJavaClass(finalizer)
            # case tree: TypeApply =>
            # case tree: Super =>
            case SeqLiteral(elems, _): elems.foreach(assertIdentNotJavaClass)
            # case tree: TypeTree =>
            # case tree: SingletonTypeTree =>
            # case tree: RefinedTypeTree =>
            # case tree: AppliedTypeTree =>
            # case tree: ByNameTypeTree =>
            # case tree: TypeBoundsTree =>
            # case tree: Alternative =>
            # case tree: PackageDef =>
            case Annotated(arg, _): assertIdentNotJavaClass(arg)
            case _: ()

        open def isSymWithoutDef(sym: Symbol)(using Context): Boolean =
            sym.`is`(PhantomSymbol) or sym.isContextBoundCompanion

        override open def excludeFromDoubleDeclCheck(sym: Symbol)(using Context): Boolean =
            """ Exclude from double definition checks any erased symbols that were
                made `private` in phase `UnlinkErasedDecls`. These symbols will be removed
                completely in phase `Erasure` if they are defined in a currently compiled unit.
            """
            sym.isEffectivelyErased and sym.`is`(Private) and not sym.initial.`is`(Private)

        open def checkSuper(tree: Tree)(using ctx: Context): Unit =
            """ Check that all invariants related to Super and SuperType are met"""
            match tree:
            case Super(qual, mix):
                match tree.tpe:
                case SuperType(thistpe, supertpe) as tp:
                    if (not mix.isEmpty):
                        assert(
                            supertpe.isInstanceOf[TypeRef],
                            s"Precondition of pickling violated: the supertpe in {tp} is not a TypeRef even though {tree} has a non-empty mix"
                        )
                case tp: assert(False, s"The type of a Super tree must be a SuperType, but {tree} has type {tp}")
            case _:
                match tree.tpe:
                case (tp: SuperType):
                    assert(False, s"The type of a non-Super tree must not be a SuperType, but {tree} has type {tp}")
                case _: ()

        override open def typed(tree: untpd.Tree, pt: Type = WildcardType)(using Context): Tree =
            trace(i"checking {tree} against {pt}"):
                tpdTree = super.typed(tree, pt)
                Typer.assertPositioned(tree)
                checkSuper(tpdTree)
                if (ctx.erasedTypes):
                    # Can't be checked in earlier phases since `checkValue` is only run in
                    # Erasure (because running it in Typer would force too much)
                    checkIdentNotJavaClass(tpdTree)
                tpdTree

        override open def typedUnadapted(tree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
            try:
                res =
                    match tree:
                    case (_: untpd.TypedSplice) | (_: untpd.Thicket) | (_: EmptyValDef[_]):
                        super.typedUnadapted(tree, pt, locked)
                    case _ if tree.isType: promote(tree)
                    case _:
                        tree1 = super.typedUnadapted(tree, pt, locked)
                        if tree.hasType: #[ it might not be typed because Typer sometimes constructs new untyped trees and resubmits them to typedUnadapted ]# checkType(tree1.tpe, tree.typeOpt, tree, "typedUnadapted")
                        tree1

                checkNoOrphans(res.tpe)
                phasesToCheck.foreach(_.checkPostCondition(res))
                res
            except Throwable as _ex_ :
                match _ex_ :
                case (ex: Exception) if not ctx.run.enrichedErrorMessage:
                    treeStr = tree.show(using ctx.withPhase(ctx.phase.prev.megaPhase))
                    printer.println:
                        ctx.run.enrichErrorMessage:
                            s"exception while retyping {treeStr} of class {tree.className} # {tree.uniqueId}"
                    raise ex
                case _: raise

        open def checkNotRepeated(tree: Tree)(using Context): {tree} =
            def allowedRepeated = tree.tpe.widen.isRepeatedParam
            assert(
                not tree.tpe.widen.isRepeatedParam or allowedRepeated,
                i"repeated parameter type not allowed here: {tree}"
            )
            tree

        open def isMethodType(pt: Type)(using Context): Boolean =
            """ Check that all methods have MethodicType"""
            match pt:
            case (at: AnnotatedType): isMethodType(at.parent)
            case (_: MethodicType): True  # MethodType, ExprType, PolyType
            case _: False

        override open def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
            assert(tree.isTerm or not ctx.isAfterTyper, tree.show + " at " + ctx.phase)
            assert(
                tree.isType or ctx.mode.`is`(Mode.Pattern) and untpd.isWildcardArg(tree) or not needsSelect(tree.typeOpt),
                i"bad type {tree.tpe} for {tree} # {tree.uniqueId}"
            )
            if ctx.erasedTypes or enclosingInlineds.exists(_.symbol.`is`(Macro)):
                # relax the check for macro generated references to primaryConstructor parameters in the class's LocalDummy
                # - they are moved to primaryConstructor in the Constructors phase anyway and there were issues here with
                # the sourcecode community-build project and i25159-b based on it.
                isPrimaryConsParam = tree.symbol.`is`(Param) and tree.symbol.maybeOwner.isPrimaryConstructor

                isInLocalDummyOfThatClass =
                    ctx.owner.ownersIterator.exists: sym =>
                        sym.isLocalDummy and tree.symbol.maybeOwner.maybeOwner == sym.enclosingClass

                if not (isPrimaryConsParam and isInLocalDummyOfThatClass): assertDefined(tree)
            else: assertDefined(tree)
            checkNotRepeated(super.typedIdent(tree, pt))

        override open def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree =
            """ Makes sure the symbol in the tree can be approximately reconstructed by
                calling `member` on the qualifier type.
                Approximately means: The two symbols might be different but one still overrides the other.
            """
            assert(tree.isTerm or not ctx.isAfterTyper, tree.show + " at " + ctx.phase)
            tpe = tree.typeOpt

            # PolyFunction apply method stay structural until Erasure
            isRefinedFunctionApply =
                (tree.name `eq` nme.apply) and tree.qualifier.typeOpt.derivesFrom(defn.PolyFunctionClass)

            # Outer selects are pickled specially so don't require a symbol
            isOuterSelect = tree.name.`is`(OuterSelectName)
            isPrimitiveArrayOp = ctx.erasedTypes and nme.isPrimitiveName(tree.name)
            if not (tree.isType or isRefinedFunctionApply or isOuterSelect or isPrimitiveArrayOp):
                denot = tree.denot
                assert(denot.exists, i"Selection {tree} with type {tpe} does not have a denotation")
                assert(
                    denot.symbol.exists,
                    i"Denotation {denot} of selection {tree} with type {tpe} does not have a symbol, qualifier type = {tree.qualifier.typeOpt}"
                )
            sym = tree.symbol

            symIsFixed =
                match tpe:
                case (tpe: TermRef): ctx.erasedTypes or not tpe.isPrefixDependentMemberRef
                case _: False

            if (sym.exists and not sym.`is`(Private) and not symIsFixed and not isOuterSelect):  # outer selects have effectively fixed symbols
                qualTpe = tree.qualifier.typeOpt
                member = if (sym.`is`(Private)): qualTpe.member(tree.name) else: qualTpe.nonPrivateMember(tree.name)
                memberSyms = member.alternatives.map(_.symbol)
                assert(
                    memberSyms.exists(mbr =>
                        sym == mbr or sym.overriddenSymbol(mbr.owner.asClass) == mbr
                        or mbr.overriddenSymbol(sym.owner.asClass) == sym
                    ),
                    i"symbols differ for {tree}\n                  |was                 : {sym}\n                  |alternatives by type: {memberSyms}%, % of types {memberSyms.map(_.info)}%, %\n                  |qualifier type      : {qualTpe}\n                  |tree type           : {tree.typeOpt} of class {tree.typeOpt.getClass}"
                )
            checkNotRepeated(super.typedSelect(tree, pt))

        override open def typedThis(tree: untpd.This)(using Context): Tree =
            res = super.typedThis(tree)
            cls = res.symbol
            assert(
                cls.isStaticOwner or ctx.owner.isContainedIn(cls),
                i"error while typing {tree}, {ctx.owner} is not contained in {cls}"
            )
            res

        override open def typedSuper(tree: untpd.Super, pt: Type)(using Context): Tree =
            assert(
                tree.qual.typeOpt.isInstanceOf[ThisType],
                i"expect prefix of Super to be This, actual = {tree.qual}"
            )
            super.typedSuper(tree, pt)

        override open def typedNew(tree: untpd.New, pt: Type)(using Context): Tree =
            tree1 = super.typedNew(tree, pt).asInstanceOf[tpd.New]
            sym = tree1.tpe.typeSymbol
            if postTyperPhase <= ctx.phase:  # postTyper checks that `New` nodes can be instantiated
                assert(not tree1.tpe.isInstanceOf[TermRef], s"New should not have a TermRef type: {tree1.tpe}")
                assert(  # TODO add check for module initialization after erasure (LazyVals transformation)
                    not sym.`is`(Module) or ctx.erasedTypes or ctx.owner == sym.companionModule,
                    i"new of {sym} module should only exist in {sym.companionModule} but was in {ctx.owner}"
                )
            tree1

        override open def typedApply(tree: untpd.Apply, pt: Type)(using Context): Tree =
            match tree:
            case Apply(Select(qual, nme.CONSTRUCTOR), _) if not ctx.phase.erasedTypes and defn.isSpecializedTuple(qual.typeOpt.typeSymbol):
                promote(tree)
            # e.g. `new Tuple2$mcII$sp(7, 8)` should keep its `(7, 8)` type instead of `Tuple2$mcII$sp`
            case _: super.typedApply(tree, pt)

        override open def typedTyped(tree: untpd.Typed, pt: Type)(using Context): Tree =
            tpt1 = checkSimpleKinded(typedType(tree.tpt))

            expr1 =
                match tree.expr:
                case (id: untpd.Ident) if (ctx.mode `is` Mode.Pattern) and untpd.isVarPattern(id) and (id.name == nme.WILDCARD or id.name == nme.WILDCARD_STAR):
                    tree.expr.withType(tpt1.tpe)
                case _:
                    var pt1 := tpt1.tpe
                    if pt1.isRepeatedParam:
                        pt1 := pt1.translateFromRepeated(toArray = tree.expr.typeOpt.derivesFrom(defn.ArrayClass))

                    isAfterInlining =
                        inliningPhase = ctx.base.inliningPhase
                        inliningPhase.exists and ctx.phase.id > inliningPhase.id

                    if isAfterInlining:
                        # The staging phase destroys in CrossStageSafety the property that
                        # tree.expr.tpe <:< pt1. A test case where this arises is run-macros/enum-nat-macro.
                        # We should follow up why this happens. If the problem is fixed, we can
                        # drop the isAfterInlining special case. To reproduce the problem, just
                        # change the condition from `isAfterInlining` to `false`.
                        typed(tree.expr)
                    else:
                        #println(i"typing $tree, ${tree.expr.typeOpt}, $pt1, ${ctx.mode is Mode.Pattern}")
                        typed(tree.expr, pt1)

            untpd.cpy.Typed(tree)(expr1, tpt1).withType(tree.typeOpt)

        private def checkOwner(tree: untpd.Tree)(using Context): Unit =
            def ownerMatches(symOwner: Symbol, ctxOwner: Symbol): Boolean =
                symOwner == ctxOwner or ctxOwner.isWeakOwner and ownerMatches(symOwner, ctxOwner.owner)

            assert(
                ownerMatches(tree.symbol.owner, ctx.owner),
                i"bad owner; {tree.symbol} has owner {tree.symbol.owner}, expected was {ctx.owner}\n" + i"owner chain = {tree.symbol.ownersIterator.toList}%, %, ctxOwners = {ctx.outersIterator.map(_.owner).toList}%, %"
            )

        private def checkParents(tree: untpd.TypeDef)(using Context): Unit =
            val TypeDef(_, impl: Template) = (tree: @unchecked)
            assert(ctx.owner.isClass)
            sym = ctx.owner.asClass
            if not sym.isPrimitiveValueClass: TreeChecker.checkParents(sym, impl.parents, assert)

        override open def typedTypeDef(tdef: untpd.TypeDef, sym: Symbol)(using Context): Tree =
            assert(
                sym.info.isInstanceOf[ClassInfo | TypeBounds],
                i"wrong type, expect a template or type bounds for {sym.fullName}, but found: {sym.info}"
            )
            if sym.isClass: checkParents(tdef)
            super.typedTypeDef(tdef, sym)

        override open def typedClassDef(cdef: untpd.TypeDef, cls: ClassSymbol)(using Context): Tree =
            val TypeDef(_, Template(constr, _, _, _) as impl) = (cdef: @unchecked)
            assert(cdef.symbol == cls)
            assert(impl.symbol.owner == cls)
            assert(
                constr.symbol.owner == cls,
                i"constr {constr.symbol} in {cdef} has wrong owner; should be {cls} but is {constr.symbol.owner}"
            )
            assert(
                cls.primaryConstructor == constr.symbol,
                i"mismatch, primary constructor {cls.primaryConstructor}, in tree = {constr.symbol}"
            )
            checkOwner(impl)
            checkOwner(impl.constr)
            checkParents(cdef)

            def isNonMagicalMember(x: Symbol) =
                not x.isValueClassConvertMethod and not x.name.`is`(DocArtifactName)

            decls = cls.classInfo.decls.toList.toSet.filter(isNonMagicalMember)
            defined = impl.body.map(_.symbol)
            symbolsMissingDefs = (decls -- defined - constr.symbol).filterNot(isSymWithoutDef)
            assert(
                symbolsMissingDefs.isEmpty,
                i"{cls} tree does not define members: {symbolsMissingDefs.toList}%, %\n           |expected: {decls.toList}%, %\n           |defined: {defined}%, %"
            )
            super.typedClassDef(cdef, cls)

        override open def typedValDef(vdef: untpd.ValDef, sym: Symbol)(using Context): Tree =
            tpdTree = super.typedValDef(vdef, sym)
            match vdef.tpt.tpe:
            case (_: ValueType): ()  # ok
            case (_: ExprType) if sym.isOneOf(TermParamOrAccessor): ()  # ok
            case _:
                assert(False, i"wrong type, expected a value type for {sym.fullName}, but found: {sym.info}")
            tpdTree

        override open def typedDefDef(ddef: untpd.DefDef, sym: Symbol)(using Context): Tree =
            def defParamss = ddef.paramss.filter(not _.isEmpty).nestedMap(_.symbol)
            def layout(symss: List[List[Symbol]]): String = symss.map(syms => i"({syms}%, %)").mkString
            assert(
                ctx.erasedTypes or sym.rawParamss == defParamss,
                i"param mismatch for {sym.showLocated}:\n           |defined in tree  = {layout(defParamss)}\n           |stored in symbol = {layout(sym.rawParamss)}"
            )
            withDefinedSyms(ddef.paramss.flatten):
                if (not sym.isClassConstructor and not (sym.name `eq` nme.STATIC_CONSTRUCTOR)):
                    assert(isValidJVMMethodName(sym.name.encode), s"{sym.name.debugString} name is invalid on jvm")
                ddef.termParamss.foreach: _ =>
                    _.foreach: vparam =>
                        assert(
                            vparam.symbol.`is`(Param),
                            s"Parameter {vparam.symbol} of {sym.fullName} does not have flag `Param` set"
                        )
                        assert(
                            not vparam.symbol.isOneOf(AccessFlags),
                            s"Parameter {vparam.symbol} of {sym.fullName} has invalid flag(s): {(vparam.symbol.flags & AccessFlags).flagsString}"
                        )
                tpdTree = super.typedDefDef(ddef, sym)
                assert(
                    isMethodType(sym.info),
                    i"wrong type, expect a method type for {sym.fullName}, but found: {sym.info}"
                )
                tpdTree

        override open def typedCase(tree: untpd.CaseDef, sel: Tree, selType: Type, pt: Type)(using Context): CaseDef =
            withPatSyms(tpd.patVars(tree.pat.asInstanceOf[tpd.Tree]))(super.typedCase(tree, sel, selType, pt))

        override open def typedClosure(tree: untpd.Closure, pt: Type)(using Context): Tree =
            if (not ctx.phase.lambdaLifted):
                match nestingBlock:
                case Block((meth: untpd.DefDef) :: Nil, closure: untpd.Closure) as block:
                    assert(
                        meth.symbol == closure.meth.symbol,
                        "closure.meth symbol not equal to method symbol. Block: " + block.show
                    )
                case (block: untpd.Block):
                    assert(
                        False,
                        "function literal are not properly formed as a block of DefDef and Closure. Found: " + tree.show + " Nesting block: " + block.show
                    )
                case None:
                    assert(
                        False,
                        "function literal are not properly formed as a block of DefDef and Closure. Found: " + tree.show + " Nesting block: null"
                    )
            super.typedClosure(tree, pt)

        override open def typedBlock(tree: untpd.Block, pt: Type)(using Context): Tree =
            withBlock(tree)(withDefinedSyms(tree.stats)(super.typedBlock(tree, pt)))

        override open def typedInlined(tree: untpd.Inlined, pt: Type)(using Context): Tree =
            withDefinedSyms(tree.bindings)(super.typedInlined(tree, pt))

        override open def typedStats(trees: List[untpd.Tree], exprOwner: Symbol)(using Context): (List[Tree], Context) =
            """ Check that all defined symbols have legal owners.
                An owner is legal if it is either the same as the context's owner
                or there's an owner chain of valdefs starting at the context's owner and
                reaching up to the symbol's owner. The reason for this relaxed matching
                is that we should be able to pull out an expression as an initializer
                of a helper value without having to do a change owner traversal of the expression.
            """
            for tree in trees:
                match tree:
                case (tree: untpd.DefTree): checkOwner(tree)
                case (_: untpd.Thicket):
                    assert(False, i"unexpanded thicket {tree} in statement sequence {trees}%\n%")
                case _: ()
            super.typedStats(trees, exprOwner)

        override open def typedLabeled(tree: untpd.Labeled)(using Context): Labeled =
            checkOwner(tree.bind)
            withDefinedSyms(tree.bind :: Nil)(super.typedLabeled(tree))

        override open def typedReturn(tree: untpd.Return)(using Context): Return =
            tree1 = super.typedReturn(tree)
            val `from` = tree1.`from`
            fromSym = `from`.symbol
            if (fromSym.`is`(Label)): assertDefined(`from`)
            tree1

        override open def typedWhileDo(tree: untpd.WhileDo)(using Context): Tree =
            assert(
                (tree.cond `ne` EmptyTree) or ctx.phase.refChecked,
                i"invalid empty condition in while at {tree}"
            )
            super.typedWhileDo(tree)

        override open def typedQuote(tree: untpd.Quote, pt: Type)(using Context): Tree =
            if ctx.phase <= stagingPhase.prev:
                assert(tree.tags.isEmpty, i"unexpected tags in Quote before staging phase: {tree.tags}")
            else:
                assert(
                    not tree.body.isInstanceOf[untpd.Splice] or inInlineMethod,
                    i"missed quote cancellation in {tree}"
                )
                assert(
                    not tree.body.isInstanceOf[untpd.Hole] or inInlineMethod,
                    i"missed quote cancellation in {tree}"
                )
                if StagingLevel.level != 0:
                    assert(
                        tree.tags.isEmpty,
                        i"unexpected tags in Quote at staging level {StagingLevel.level}: {tree.tags}"
                    )
            for tag in tree.tags: assert(tag.isInstanceOf[RefTree], i"expected RefTree in Quote but was: {tag}")
            tree1 = super.typedQuote(tree, pt)
            for tag in tree.tags:
                assert(
                    tag.typeOpt.derivesFrom(defn.QuotedTypeClass),
                    i"expected Quote tag to be of type `Type` but was: {tag.tpe}"
                )
            match tree1:
            case Quote(body, targ :: Nil) if body.isType:
                assert(
                    not (body.tpe =:= targ.tpe.select(tpnme.Underlying)),
                    i"missed quote cancellation in {tree1}"
                )
            case _: ()
            tree1

        override open def typedSplice(tree: untpd.Splice, pt: Type)(using Context): Tree =
            if stagingPhase <= ctx.phase:
                assert(
                    not tree.expr.isInstanceOf[untpd.Quote] or inInlineMethod,
                    i"missed quote cancellation in {tree}"
                )
            super.typedSplice(tree, pt)

        override open def typedQuotePattern(tree: untpd.QuotePattern, pt: Type)(using Context): Tree =
            assert(ctx.mode.`is`(Mode.Pattern))
            for binding in tree.bindings:
                assert(
                    binding.isInstanceOf[untpd.Bind],
                    i"expected Bind in QuotePattern bindings but was: {binding}"
                )
            super.typedQuotePattern(tree, pt)

        override open def typedSplicePattern(tree: untpd.SplicePattern, pt: Type)(using Context): Tree =
            assert(ctx.mode.isQuotedPattern)

            def isAppliedIdent(rhs: untpd.Tree): Boolean =
                match rhs:
                case (_: Ident): True
                case (rhs: GenericApply): isAppliedIdent(rhs.fun)
                case _: False

            def isEtaExpandedIdent(arg: untpd.Tree): Boolean =
                match arg:
                case closureDef(ddef): isAppliedIdent(ddef.rhs) or isEtaExpandedIdent(ddef.rhs)
                case _: False

            for arg in tree.args:
                assert(
                    arg.isInstanceOf[untpd.Ident] or isEtaExpandedIdent(arg),
                    i"HOAS argument expected Ident or eta-expanded Ident but was: {arg}"
                )
            super.typedSplicePattern(tree, pt)

        override open def typedHole(tree: untpd.Hole, pt: Type)(using Context): Tree =
            val Hole(isTerm, idx, args, content) as tree1 = (super.typedHole(tree, pt): @unchecked)
            assert(idx >= 0, i"hole should not have negative index: {tree}")
            assert(isTerm or tree.args.isEmpty, i"type hole should not have arguments: {tree}")

            # Check that we only add the captured type `T` instead of a more complex type like `List[T]`.
            # If we have `F[T]` with captured `F` and `T`, we should list `F` and `T` separately in the args.
            def isAllowedTypeArg(tp: Type): Boolean =
                match tp.dealias:
                case (_: TypeRef) | (_: TermRef) | (_: ThisType): True
                case (tp: AndType): isAllowedTypeArg(tp.tp1) and isAllowedTypeArg(tp.tp2)
                case _: False

            for arg in args:
                assert(arg.isTerm or isAllowedTypeArg(arg.tpe), "Unexpected type arg in Hole: " + arg.tpe)
            # Check result type of the hole
            if isTerm: assert(tree1.typeOpt <:< pt) else: assert(tree1.typeOpt =:= pt)

            # Check that the types of the args conform to the types of the contents of the hole
            argQuotedTypes =
                args.map: arg =>
                    if arg.isTerm:
                        tpe =
                            match arg.typeOpt.widenTermRefExpr:
                            case (_: MethodicType):
                                # Special erasure for captured function references
                                # See `SpliceTransformer.transformCapturedApplication`
                                defn.AnyType
                            case tpe: tpe

                        defn.QuotedExprClass.typeRef.appliedTo(tpe)
                    else: defn.QuotedTypeClass.typeRef.appliedTo(arg.typeOpt)

            expectedResultType =
                if isTerm: defn.QuotedExprClass.typeRef.appliedTo(tree1.typeOpt)
                else: defn.QuotedTypeClass.typeRef.appliedTo(tree1.typeOpt)

            contextualResult =
                defn.FunctionNOf(List(defn.QuotesClass.typeRef), expectedResultType, isContextual = True)

            expectedContentType = defn.FunctionNOf(argQuotedTypes, contextualResult)
            assert(
                content.typeOpt =:= expectedContentType,
                i"unexpected content of hole\nexpected: {expectedContentType}\nwas: {content.typeOpt}"
            )
            tree1

        override open def ensureNoLocalRefs(tree: Tree, pt: Type, localSyms: => List[Symbol])(using Context): Tree =
            tree

        override open def adapt(tree: Tree, pt: Type, locked: TypeVars)(using Context): Tree =
            def isPrimaryConstructorReturn =
                ctx.owner.isPrimaryConstructor and pt.isRef(ctx.owner.owner) and tree.tpe.isRef(defn.UnitClass)

            if ctx.mode.isExpr and not tree.isEmpty and not isPrimaryConstructorReturn and not pt.isInstanceOf[FunOrPolyProto]:
                checkType(tree.tpe, pt, tree, "adapt")
            tree

        override open def simplify(tree: Tree, pt: Type, locked: TypeVars)(using Context): {tree} = tree

        private def checkType(tp1: Type, tp2: Type, tree: untpd.Tree, step: String)(using Context) =
            # Accept NoType <:< NoType as true
            assert((tp1 `eq` tp2) or (tp1 <:< tp2), local:
                mismatch = TypeMismatch(tp1, tp2, `None`)
                i"|Type Mismatch (while checking {step}):\n            |Position: {tree.srcPos.sourcePos.showLineColumn}\n            |{mismatch.message}{mismatch.explanation}\n            |tree = {tree} {tree.className}".stripMargin
            )

    open class LocalChecker(phasesToCheck: Seq[Phase]) extends Checker(phasesToCheck: Seq[Phase]):
        """ Tree checker that can be applied to a local tree."""
        override open def assertDefined(tree: untpd.Tree)(using Context): Unit =
            # Only check definitions nested in the local tree
            if nowDefinedSyms.contains(tree.symbol.maybeOwner): super.assertDefined(tree)

    @nowarn("msg=Catching AssertionError can lead to unexpected behavior") def checkMacroGeneratedTree(original: tpd.Tree, expansion: tpd.Tree)(using Context): Unit =  # backwards compat
        if ctx.settings.XcheckMacros.value:
            # We want to make sure that transparent inline macros are checked in the same way that
            # non-transparent macros are, so we try to prepare a context which would make
            # the checks behave the same way for both types of macros.
            #
            # E.g. Different instances of skolem types are by definition not able to be a subtype of
            # one another, however in practice this is only upheld during typer phase, and we do not want
            # it to be upheld during this check.
            # See issue: #17009
            checkingCtx = ctx.fresh.setReporter(ctx.reporter).setPhase(ctx.base.inliningPhase)
            phases = ctx.base.allPhases.toList
            treeChecker = new LocalChecker(previousPhases(phases))

            def reportMalformedMacroTree(msg: String | Null, err: Throwable | Null) =
                stack =
                    if not ctx.settings.Ydebug.value: "\nstacktrace available when compiling with `-Ydebug`"
                    else if err == None or err.getStackTrace == None: "  no stacktrace"
                    else: err.getStackTrace.mkString("  ", "  \n", "")

                report.error(
                    em"Malformed tree was found while expanding macro with -Xcheck-macros.\n              |The tree does not conform to the compiler's tree invariants.\n              |\n              |Macro was:\n              |{scala.quoted.runtime.impl.QuotesImpl.showDecompiledTree(original)}\n              |\n              |The macro returned:\n              |{scala.quoted.runtime.impl.QuotesImpl.showDecompiledTree(expansion)}\n              |\n              |Error:\n              |{msg}\n              |{stack}\n              |",
                    original
                )

            previousErrorCount = checkingCtx.reporter.errorCount
            try:
                treeChecker.typed(expansion)(using checkingCtx)
                for error in checkingCtx.reporter.allErrors.drop(previousErrorCount):
                    reportMalformedMacroTree(error.message, None)
            except AssertionError as err: reportMalformedMacroTree(err.getMessage, err)

    private[TreeChecker] def previousPhases(phases: List[Phase])(using Context): List[Phase] =
        match phases:
        case (phase: MegaPhase) :: phases1:
            subPhases = phase.miniPhases
            previousSubPhases = previousPhases(subPhases.toList)
            if (previousSubPhases.length == subPhases.length): previousSubPhases ::: previousPhases(phases1)
            else: previousSubPhases
        case phase :: phases1 if phase `ne` ctx.phase: phase :: previousPhases(phases1)
        case _: Nil
