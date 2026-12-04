# package dotty.tools.dotc
# package transform
from .ast import *
from .ast.Desugar import desugar
from .desugar import ForArtifact, PatternVar, UntupledParam
from .tpd import *
from .untpd import ImportSelector
from .core import *
from .Contexts import *
from .Decorators import *
from .Flags import *
from .Names import Name, SimpleName, DerivedName, TermName, termName
from .NameKinds import BodyRetainerName, ContextFunctionParamName, DefaultGetterName, WildcardParamName
from .NameOps import isReplWrapperName, setterName
from .Scopes import newScope
from .StdNames import nme
from .Symbols import NoSymbol, Symbol, defn, isDeprecated
from .Types import *
from .reporting import CodeAction, Diagnostic
from .reporting.messages import UnusedSymbol
from .rewrites.Rewrites import ActionPatch
from .MegaPhase import MiniPhase
from .typer import ImportInfo, Typer, TyperPhase
from .typer.Deriving import OriginalTypeClass
from .typer.Implicits import RenamedImplicitRef
from .util import Property, Spans, SrcPos
from .Spans import Span
from .util.Chars import isLineBreakChar, isWhitespace
from .util.chaining import *
from java.util import IdentityHashMap
from scala.collection import mutable
from .mutable import ArrayBuilder
from .CheckUnused import *

open class CheckUnused #[private]# (phaseMode: PhaseMode, suffix: String) extends MiniPhase:
    """ A compiler phase that checks for unused imports or definitions."""
    override open def phaseName: String = s"checkUnused{suffix}"
    override open def description: String = "check for unused elements"

    override open def runsAfter =
        Set:
            match phaseMode:
            case PhaseMode.Aggregate: TyperPhase.name
            case PhaseMode.Resolve: Inlining.name
            case PhaseMode.Report: PatternMatcher.name

    override open def isEnabled(using Context): Boolean = ctx.settings.WunusedHas.any

    override open def isRunnable(using Context): Boolean =
        super.isRunnable and ctx.settings.WunusedHas.any and not ctx.isJava

    override open def prepareForUnit(tree: Tree)(using Context): Context =
        infos =
            tree.getAttachment(refInfosKey).getOrElse(RefInfos().tap(tree.withAttachment(refInfosKey, _)))

        ctx.fresh.setProperty(refInfosKey, infos)

    override open def transformUnit(tree: Tree)(using Context): {tree} =
        if phaseMode == PhaseMode.Report:
            reportUnused()
            tree.removeAttachment(refInfosKey)
        tree

    override open def transformIdent(tree: Ident)(using Context): {tree} =
        name = tree.removeAttachment(OriginalName).getOrElse(tree.name)
        if tree.symbol.exists:
            # if in an inline expansion, resolve at summonInline (synthetic pos) or in an enclosing call site
            resolvingImports =
                tree.srcPos.isUserCode(using if tree.hasAttachment(InlinedParameter): ctx.outer else: ctx)
                or tree.srcPos.isZeroExtentSynthetic
            # take as summonInline

            if not ignoreTree(tree):
                def loopOverPrefixes(prefix: Type, depth: Int): Unit =
                    if depth < 10 and prefix.exists and not prefix.classSymbol.isEffectiveRoot:
                        resolveUsage(prefix.classSymbol, nme.NO_NAME, NoPrefix, tree.srcPos, resolvingImports)
                        loopOverPrefixes(prefix.normalizedPrefix, depth + 1)

                if tree.srcPos.isZeroExtentSynthetic: loopOverPrefixes(tree.typeOpt.normalizedPrefix, depth = 0)
                resolveUsage(
                    tree.symbol,
                    name,
                    tree.typeOpt.importPrefix.skipPackageObject,
                    tree.srcPos,
                    resolvingImports
                )
        else if tree.hasType:
            resolveUsage(tree.tpe.classSymbol, name, tree.tpe.importPrefix.skipPackageObject, tree.srcPos)
        tree

    # import x.y; y may be rewritten x.y, also import x.z as y
    override open def transformSelect(tree: Select)(using Context): {tree} =
        name = tree.removeAttachment(OriginalName).getOrElse(nme.NO_NAME)

        inline def isImportable =
            tree.qualifier.srcPos.isSynthetic and tree.qualifier.tpe.matchWith:
                case ThisType(_) | SuperType(_, _): False
                case qualtpe: qualtpe.isStable

        sym = tree.symbol.orElse(tree.typeOpt.resultType.typeSymbol)
        if tree.srcPos.isSynthetic and sym == defn.TypeTest_unapply:
            match tree.qualifier.tpe.underlying.finalResultType:
            case AppliedType(tycon, args):
                res =  # T in TypeTest[-S, T]  # T in Typeable[T]
                    if tycon.typeSymbol == defn.TypeTestClass: args(1)
                    else if tycon.typeSymbol == defn.TypeableType: args(0)
                    else: return tree

                target = res.dealias.typeSymbol
                resolveUsage(target, target.name, res.importPrefix.skipPackageObject, tree.srcPos)  # case _: T =>
            case _: ()
        else if isImportable or name.exists(_ != sym.name):
            if not ignoreTree(tree): resolveUsage(sym, name, tree.qualifier.tpe, tree.srcPos)
        else if not ignoreTree(tree): refUsage(sym, tree.srcPos)
        tree

    override open def transformLiteral(tree: Literal)(using Context): {tree} =
        tree.getAttachment(Typer.AdaptedTree).foreach(transformAllDeep)
        tree

    override open def prepareForCaseDef(tree: CaseDef)(using Context): Context =
        nowarner.traverse(tree.pat)
        ctx

    override open def prepareForApply(tree: Apply)(using Context): Context =
        # ignore tupling of for assignments, as they are not usages of vars
        if tree.hasAttachment(ForArtifact):
            match tree:
            case Apply(TypeApply(Select(fun, nme.apply), _), args):
                if fun.symbol.`is`(Module) and defn.isTupleClass(fun.symbol.companionClass):
                    args.foreach(_.withAttachment(ForArtifact, ()))
            case _: ()
        else if not tree.tpe.isInstanceOf[MethodOrPoly]:
            f = funPart(tree)
            if f.symbol.isConstructor:
                match f:
                case Select(_: New, nme.CONSTRUCTOR) if ctx.outersIterator.exists(_.owner `eq` f.symbol.owner):
                    ignoreArgsOfSelfConstruction(tree, f.symbol)
                case _: ()
        ctx

    override open def transformApply(tree: Apply)(using Context): {tree} =
        # check for multiversal equals
        match tree:
        case Apply(Select(left, nme.Equals | nme.NotEquals), right :: Nil):
            caneq = defn.CanEqualClass.typeRef.appliedTo(left.tpe.widen :: right.tpe.widen :: Nil)
            resolveScoped(caneq, tree.srcPos)
        case tree: refUsage(tree.tpe.typeSymbol, tree.srcPos)
        tree

    override open def transformTypeApply(tree: TypeApply)(using Context): {tree} =
        if tree.symbol.exists and tree.symbol.isConstructor: refUsage(tree.symbol.owner, tree.srcPos)  # redundant with use of resultType in transformSelect of fun
        tree

    override open def prepareForAssign(tree: Assign)(using Context): Context =
        if tree.lhs.symbol.exists:
            refInfos.addAssignmentTarget(tree.lhs.symbol)
            ctx.fresh.setProperty(EnclosingAssigns, tree :: enclosingAssigns)
        else: ctx

    override open def prepareForMatch(tree: Match)(using Context): Context =
        # allow case.pat against tree.selector (simple var pat only for now)
        match tree.selector:
        case Ident(nm): tree.cases.foreach(k => allowVariableBindings(List(nm), List(k.pat)))
        case _: ()
        ctx

    override open def transformMatch(tree: Match)(using Context): {tree} =
        if tree.isInstanceOf[InlineMatch] and tree.selector.isEmpty:
            sf = defn.Compiletime_summonFrom
            resolveUsage(sf, sf.name, NoPrefix, tree.srcPos)
        tree

    override open def transformTypeTree(tree: TypeTree)(using Context): {tree} =
        match tree.tpe:
        case AnnotatedType(_, annot): transformAllDeep(annot.tree)
        case tpt if not tree.isInferred and tpt.typeSymbol.exists:
            resolveUsage(tpt.typeSymbol, tpt.typeSymbol.name, NoPrefix, tree.srcPos)
        case _: ()
        tree

    override open def prepareForInlined(tree: Inlined)(using Context): Context =
        if tree.inlinedFromOuterScope: tree.expansion.putAttachment(InlinedParameter, ())
        ctx

    override open def transformInlined(tree: Inlined)(using Context): {tree} =
        if not tree.call.isEmpty:
            if not refInfos.calls.containsKey(tree.call):
                refInfos.calls.put(tree.call, ())
                transformAllDeep(tree.call)
        tree

    override open def prepareForBind(tree: Bind)(using Context): Context =
        register(tree)
        ctx

    #[ cf QuotePattern
    override def transformBind(tree: Bind)(using Context): tree.type =
      tree.symbol.info match
      case TypeBounds(lo, hi) =>
        def resolve(tpe: Type): Unit =
          val sym = tpe.typeSymbol
          if sym.exists then
            resolveUsage(sym, sym.name, NoPrefix)
        resolve(lo)
        resolve(hi)
      case _ =>
      tree
    ]#

    override open def prepareForValDef(tree: ValDef)(using Context): Context =
        if not tree.symbol.`is`(Deferred) and tree.rhs.symbol != defn.Predef_undefined: register(tree)
        relax(tree.rhs, tree.tpt.tpe)
        if tree.symbol.isAllOf(EnumCase): ctx.outer else: ctx

    override open def transformValDef(tree: ValDef)(using Context): {tree} =
        traverseAnnotations(tree.symbol)
        if tree.name.startsWith("derived$") and tree.hasType:
            def loop(t: Tree): Unit =
                match t:
                case Ident(name):
                    resolveUsage(t.tpe.typeSymbol, name, t.tpe.underlyingPrefix.skipPackageObject, tree.srcPos)
                case Select(t, _): loop(t)
                case _: ()

            tree.getAttachment(OriginalTypeClass).foreach(loop)
        if tree.symbol.isAllOf(DeferredGivenFlags):
            resolveUsage(defn.Compiletime_deferred, nme.NO_NAME, NoPrefix, tree.srcPos)
        tree

    override open def prepareForDefDef(tree: DefDef)(using Context): Context =
        def trivial = tree.symbol.`is`(Deferred) or isUnconsuming(tree.rhs)
        def nontrivial = tree.symbol.isConstructor or tree.symbol.isAnonymousFunction
        def isDefault = tree.symbol.name.`is`(DefaultGetterName)
        if not nontrivial and trivial or isDefault: refInfos.skip.addOne(tree.symbol)
        if tree.symbol.`is`(Inline): refInfos.inliners += 1
        else if not tree.symbol.`is`(Deferred) and tree.rhs.symbol != defn.Predef_undefined: register(tree)
        relax(tree.rhs, tree.tpt.tpe)
        ctx

    override open def transformDefDef(tree: DefDef)(using Context): {tree} =
        traverseAnnotations(tree.symbol)
        if tree.symbol.`is`(Inline): refInfos.inliners -= 1
        if tree.symbol.isAllOf(DeferredGivenFlags):
            resolveUsage(defn.Compiletime_deferred, nme.NO_NAME, NoPrefix, tree.srcPos)
        tree

    override open def prepareForTypeDef(tree: TypeDef)(using Context): Context =
        if tree.symbol.isAllOf(EnumCase): ctx.outer else: ctx

    override open def transformTypeDef(tree: TypeDef)(using Context): {tree} =
        traverseAnnotations(tree.symbol)
        if not tree.symbol.`is`(Param): #[ type parameter to do? ]# register(tree)
        tree

    override open def prepareForStats(trees: List[Tree])(using Context): Context =
        # gather local implicits while ye may
        if not ctx.owner.isClass:
            if trees.exists(t => t.isDef and t.symbol.`is`(Given) and t.symbol.isLocalToBlock):
                scope = newScope.openForMutations
                for tree in trees:
                    if tree.isDef and tree.symbol.`is`(Given): scope.enter(tree.symbol.name, tree.symbol)
                return ctx.fresh.setScope(scope)
        ctx

    override open def transformOther(tree: Tree)(using Context): {tree} =
        match tree:
        case (imp: Import):
            register(imp)
            transformAllDeep(imp.expr)
            for selector in imp.selectors:
                if selector.isGiven:
                    match selector.bound:
                    case untpd.TypedSplice(bound): transformAllDeep(bound)
                    case _: ()
        case (exp: Export): transformAllDeep(exp.expr)
        case AppliedTypeTree(tpt, args):
            transformAllDeep(tpt)
            args.foreach(transformAllDeep)
        case RefinedTypeTree(tpt, refinements):
            transformAllDeep(tpt)
            refinements.foreach(transformAllDeep)
        case LambdaTypeTree(tparams, body):
            tparams.foreach(transformAllDeep)
            transformAllDeep(body)
        case SingletonTypeTree(ref):
            # selftype of object is not a usage
            moduleSelfRef = ctx.owner.`is`(Module) and ctx.owner == tree.symbol.companionModule.moduleClass
            if not moduleSelfRef: transformAllDeep(ref)
        case TypeBoundsTree(lo, hi, alias):
            transformAllDeep(lo)
            transformAllDeep(hi)
            transformAllDeep(alias)
        case (tree: NamedArg): transformAllDeep(tree.arg)
        case Annotated(arg, annot):
            transformAllDeep(arg)
            transformAllDeep(annot)
        case Quote(body, tags):
            transformAllDeep(body)
            tags.foreach(transformAllDeep)
        case Splice(expr): transformAllDeep(expr)
        case QuotePattern(bindings, body, quotes):
            bindings.foreach:
                case Bind(_, _) as b:
                    match b.symbol.info:
                    case TypeBounds(lo, hi):
                        def resolve(tpe: Type): Unit =
                            sym = tpe.typeSymbol
                            if sym.exists: resolveUsage(sym, sym.name, NoPrefix, tree.srcPos)

                        resolve(lo)
                        resolve(hi)
                    case _: ()
            transformAllDeep(body)
            transformAllDeep(quotes)
        case SplicePattern(body, typeargs, args):
            transformAllDeep(body)
            typeargs.foreach(transformAllDeep)
            args.foreach(transformAllDeep)
        case MatchTypeTree(bound, selector, cases):
            transformAllDeep(bound)
            transformAllDeep(selector)
            cases.foreach(transformAllDeep)
        case ByNameTypeTree(result): transformAllDeep(result)
        #case _: InferredTypeTree => // do nothing
        #case _ if tree.isType =>
        case _: ()
        tree

    private def traverseAnnotations(sym: Symbol)(using Context): Unit =
        for annot in sym.denot.annotations: transformAllDeep(annot.tree)

    open def refUsage(sym: Symbol, pos: SrcPos)(using Context): Unit =
        """ If sym is not an enclosing element with respect to the given context, record the reference

            Also check that every enclosing element is not a synthetic member
            of the sym's case class companion module.

            A reference to the LHS of a current Assign is not recorded as a usage, nor is a reference
            in its RHS that does not escape into a call that might observe the value.
        """
        if not refInfos.hasRef(sym) and not isUnobservedUpdate(sym, pos):
            isCase = sym.`is`(Case) and sym.isClass
            if:
                not:
                    ctx.outersIterator.exists: outer =>
                        owner = outer.owner
                        owner.eq(sym)
                        or isCase and owner.exists and owner.`is`(Synthetic) and owner.owner.eq(sym.companionModule.moduleClass)
            : refInfos.addRef(sym)

    private def isUnobservedUpdate(sym: Symbol, pos: SrcPos)(using Context): Boolean =
        """ Is a reference at `pos` an unobserved update of `sym`: the LHS of an enclosing assignment
            to `sym`, or a read in its RHS which does not escape into an application that might observe
            the value?
        """
        def mightObserve(rhs: Tree): Boolean =
            rhs.existsSubTree: t =>
                t.srcPos.sourcePos.contains(pos.sourcePos) and t.matchWith:
                    case (t: GenericApply): not InstrumentCoverage.isCoverageProbe(t) and not isKnownPureOp(funPart(t).symbol)
                    case (_: DefDef): True
                    case _: False

        enclosingAssigns.exists: assign =>
            assign.lhs.symbol.eq(sym) and assign.srcPos.sourcePos.contains(pos.sourcePos)
            and not mightObserve(assign.rhs)

    open def resolveUsage(sym0: Symbol, name: Name, prefix: Type, pos: SrcPos, imports: Boolean = True)(using Context): Unit =
        """ Look up a reference in enclosing contexts to determine whether it was introduced by a definition or import.
            The binding of highest precedence must then be correct.

            Unqualified locals and fully qualified globals are neither imported nor in scope;
            e.g., in `scala.Int`, `scala` is in scope for typer, but here we reverse-engineer the attribution.
            For Select, lint does not look up `<empty>.scala` (so top-level syms look like magic) but records `scala.Int`.
            For Ident, look-up finds the root import as usual. A competing import is OK because higher precedence.

            The `imports` flag is whether an identifier can mark an import as used: the flag is false
            for inlined code, except for `summonInline` (and related constructs) which are resolved at inlining.
        """
        from .PrecedenceLevels import *
        sym = sym0.userSymbol

        def matchingSelector(info: ImportInfo): ImportSelector | Null =
            qtpe = info.site

            def hasAltMember(nm: Name) =
                qtpe.member(nm).hasAltWith: alt =>
                    sameSym =
                        alt.symbol == sym or nm.isTypeName and alt.symbol.isAliasType and alt.info.dealias.typeSymbol == sym

                    sameSym and alt.symbol.isAccessibleFrom(qtpe)

            def hasAltMemberNamed(nm: Name) = qtpe.member(nm).hasAltWith(_.symbol.isAccessibleFrom(qtpe))

            def loop(sels: List[ImportSelector]): ImportSelector | Null =
                match sels:
                case sel :: sels:
                    matches =
                        if sel.isWildcard:
                            # if name is different from sym.name, it must be a rename on import, not a wildcard selector
                            # the qualifier must have the target symbol as a member
                            not name.exists(_.toTermName != sym.name.toTermName) and hasAltMember(sym.name) and:  # Normal wildcard, check that the symbol is not a given (but can be implicit)
                                if sel.isGiven:
                                    #[ Further check that the symbol is a given or implicit and conforms to the bound ]# sym.isOneOf(GivenOrImplicit) and (sel.bound.isEmpty or sym.info.finalResultType <:< sel.boundTpe)
                                    and (prefix.eq(NoPrefix) or qtpe =:= prefix)
                                else: not sym.`is`(Given)
                        else if sel.isUnimport:
                            masksMatchingMember =  # import a.b as _, b must match name
                                name != nme.NO_NAME and sels.exists(x => x.isWildcard and not x.isGiven) and not name.exists(_.toTermName != sel.name)
                                and (hasAltMemberNamed(sel.name) or hasAltMemberNamed(sel.name.toTypeName))

                            if masksMatchingMember: refInfos.sels.put(sel, ())  # imprecise due to precedence but errs on the side of false negative
                            False
                        else:
                            not name.exists(_.toTermName != sel.rename) and (prefix.eq(NoPrefix) or qtpe =:= prefix)
                            and (hasAltMember(sel.name) or hasAltMember(sel.name.toTypeName))
                    # if there is an explicit name, it must match

                    if matches: sel else: loop(sels)
                case nil: None

            loop(info.selectors)
        end matchingSelector

        def checkMember(ctxsym: Symbol): Boolean =
            ctxsym.isClass and sym.owner.isClass and ctxsym.thisType.baseClasses.contains(sym.owner)
            and ctxsym.thisType.member(sym.name).hasAltWith(d => d.containsSym(sym) and not name.exists(_ != d.name))

        # Avoid spurious NoSymbol and also primary ctors which are never warned about.
        # Selections C.this.toString should be already excluded, but backstopped here for eq, etc.
        if not sym.exists or sym.isPrimaryConstructor or sym.isEffectiveRoot or defn.topClasses(sym.owner):
            return
        # Find the innermost, highest precedence. Contexts have no nesting levels but assume correctness.
        # If the sym is an enclosing definition (the owner of a context), it does not count toward usages.
        isLocal = sym.isLocalToBlock
        var candidate: Context := NoContext
        var importer: ImportSelector | Null := None  # non-null for import context
        var precedence := NoPrecedence  # of current resolution
        var enclosed := False  # true if sym is owner of an enclosing context
        var done := False
        ctxs = ctx.outersIterator
        while not done and ctxs.hasNext:
            cur = ctxs.next()
            if cur.owner.userSymbol == sym and not sym.`is`(Package): enclosed := True  # found enclosing definition, don't record the reference
            importInfo = cur.importInfoIfImportContext
            if importInfo `ne` None:
                sel = matchingSelector(importInfo)
                if sel != None:
                    if importInfo.isRootImport:
                        if precedence.weakerThan(OtherUnit):
                            precedence := OtherUnit
                            candidate := cur
                            importer := sel
                        done := True
                    else if sel.isWildcard:
                        if precedence.weakerThan(Wildcard):
                            precedence := Wildcard
                            candidate := cur
                            importer := sel
                    else if precedence.weakerThan(NamedImport):
                        precedence := NamedImport
                        candidate := cur
                        importer := sel
            else if isLocal:
                if cur.owner `eq` sym.owner: done := True
            else if checkMember(cur.owner):
                if sym.`is`(Package) or sym.srcPos.sourcePos.source == ctx.source:
                    # local def or param

                    precedence := Definition
                    candidate := cur
                    importer := None  # ignore import in same scope; we can't check nesting level
                    done := True
                else if precedence.weakerThan(OtherUnit):
                    precedence := OtherUnit
                    candidate := cur
        # record usage and possibly an import
        if not enclosed: refUsage(sym, pos)
        if imports and candidate != NoContext and candidate.isImportContext and importer != None:
            refInfos.sels.put(importer, ())
    end resolveUsage

    open def resolveScoped(tp: Type, pos: SrcPos)(using Context): Unit =
        """ Simulate implicit search for contextual implicits in lexical scope and mark any definitions or imports as used.
            Avoid cached ctx.implicits because it needs the precise import context that introduces the given.
        """
        ctxs = ctx.outersIterator
        while ctxs.hasNext:
            cur = ctxs.next()
            importInfo = cur.importInfoIfImportContext

            val implicitRefs: List[ImplicitRef] =
                if (cur.isClassDefContext): cur.owner.thisType.implicitMembers
                else if (importInfo `ne` None): importInfo.importedImplicits
                else if (cur.isNonEmptyScopeContext): cur.scope.implicitDecls
                else: Nil

            match implicitRefs.find(ref => ref.underlyingRef.widen <:< tp):
            case Some(found: TermRef):
                refUsage(found.symbol, pos)
                if importInfo `ne` None:
                    match importInfo.selectors.find(sel => sel.isGiven or sel.rename == found.name):
                    case Some(sel): refInfos.sels.put(sel, ())
                    case _: ()
                return
            case Some(found: RenamedImplicitRef) if importInfo `ne` None:
                refUsage(found.underlyingRef.symbol, pos)
                match importInfo.selectors.find(sel => sel.rename == found.implicitName):
                case Some(sel): refInfos.sels.put(sel, ())
                case _: ()
                return
            case _: ()
    end resolveScoped

    open def register(tree: Tree)(using Context): Unit =
        """ Register new element for warnings only at typer"""
        if phaseMode `eq` PhaseMode.Aggregate: refInfos.register(tree)
end CheckUnused

object CheckUnused:
    enum PhaseMode:
        case Aggregate  # new defs are considered
        case Resolve  # no new defs, only additional references
        case Report  # report when done

    val refInfosKey = Property.StickyKey[RefInfos]
    inline def refInfos(using Context): RefInfos = ctx.property(refInfosKey).get

    private val EnclosingAssigns = Property.Key[List[Assign]]
    """ The assignments enclosing the tree being traversed, innermost first.
        Typed, unlike Context.tree, which is untyped-generic.
    """

    private def enclosingAssigns(using Context): List[Assign] =
        ctx.property(EnclosingAssigns).getOrElse(Nil)

    val OriginalName = Property.StickyKey[Name]
    """ Attachment holding the name of an Ident as written by the user."""

    def withOriginalName(tree: Tree, written: Name)(using Context): {tree} =
        """ Record the name as written by the user when it differs from the referenced
            symbol's name, such as a renamed import or a renamed extension method, so that
            CheckUnused can match the reference against the import selector that renamed it.
        """
        if tree.symbol.name != written: tree.withAttachment(OriginalName, written)
        tree

    val NoWarn = Property.StickyKey[Unit]
    """ Suppress warning in a tree, such as a patvar name allowed by special convention."""

    val Ignore = Property.StickyKey[Unit]
    """ Ignore reference."""

    val InlinedParameter = Property.StickyKey[Unit]
    """ Tree is an inlined parameter."""

    def PostTyper() = CheckUnused(PhaseMode.Aggregate, "PostTyper")
    def PostInlining() = CheckUnused(PhaseMode.Resolve, "PostInlining")
    def PostPatMat() = CheckUnused(PhaseMode.Report, "PostPatMat")

    open class RefInfos:
        open val defs = mutable.Set.empty[(Symbol, SrcPos)]  # definitions with tree pos
        open val pats = mutable.Set.empty[(Symbol, SrcPos)]  # pattern variables with tree pos
        open val refs = mutable.Set.empty[Symbol]  # references
        open val asss = mutable.Set.empty[Symbol]  # targets of assignment
        open val skip = mutable.Set.empty[Symbol]  # methods to skip (don't warn about their params)
        open val nowarn = mutable.Set.empty[Symbol]  # marked @nowarn
        open val untupled = mutable.Set.empty[Symbol]  # locals that were untupled params
        open val calls = new IdentityHashMap[Tree, Unit]  # inlined call already seen
        open val imps = new IdentityHashMap[Import, Unit]  # imports
        open val sels = new IdentityHashMap[ImportSelector, Unit]  # matched selectors

        open def register(tree: Tree)(using Context): Unit =
            match tree:
            case tree if not tree.srcPos.isUserCode: ()
            case (imp: Import):
                if inliners == 0 and languageImport(imp.expr).isEmpty and not imp.isGeneratedByEnum and not ctx.owner.name.isReplWrapperName:
                    if imp.isCompiletimeTesting: isNullified := True else: imps.put(imp, ())
            case (tree: Bind):
                if not tree.name.isInstanceOf[DerivedName] and not tree.name.`is`(WildcardParamName):
                    if tree.hasAttachment(NoWarn): nowarn.addOne(tree.symbol)
                    pats.addOne((tree.symbol, tree.namePos))
            case (tree: NamedDefTree):  # track only the ModuleClass using the object symbol, with correct namePos
                if tree.hasAttachment(PatternVar):
                    if not tree.name.isInstanceOf[DerivedName]: pats.addOne((tree.symbol, tree.namePos))
                else if (tree.symbol `ne` NoSymbol) and not tree.name.isWildcard and not tree.symbol.`is`(ModuleVal):
                    if tree.hasAttachment(UntupledParam): untupled.addOne(tree.symbol)
                    if tree.hasAttachment(NoWarn): nowarn.addOne(tree.symbol)
                    pos = if tree.name.startsWith("given_"): tree.sourcePos.focus else: tree.namePos
                    defs.addOne((tree.symbol.userSymbol, pos))
            case _: if tree.symbol `ne` NoSymbol: defs.addOne((tree.symbol, tree.srcPos))  # TODO is this a code path

        var inliners := 0  # depth of inline def (not inlined yet)
        open def addAssignmentTarget(sym: Symbol): Unit = asss.addOne(sym)
        open def addRef(sym: Symbol): Unit = refs.addOne(sym)
        open def hasRef(sym: Symbol): Boolean = refs(sym)
        # currently compiletime.testing is completely erased, so ignore the unit
        var isNullified := False
    end RefInfos

    # Names are resolved by definitions and imports, which have four precedence levels:
    object PrecedenceLevels:
        opaque type Precedence = Int
        inline def NoPrecedence: Precedence = 5
        inline def OtherUnit: Precedence = 4  # root import or def from another compilation unit via enclosing package
        inline def Wildcard: Precedence = 3  # wildcard import
        inline def NamedImport: Precedence = 2  # specific import
        inline def Definition: Precedence = 1  # def from this compilation unit

        extension (p: Precedence):
            inline def weakerThan(q: Precedence): Boolean = p > q
            inline def isNone: Boolean = p == NoPrecedence

    def reportUnused()(using Context): Unit =
        if not refInfos.isNullified:
            atPhaseBeforeTransforms(for (msg, pos, origin) in warnings: report.warning(msg, pos, origin))

    type MessageInfo = (UnusedSymbol, SrcPos, String)  # string is origin or empty

    def warnings(using Context): Array[MessageInfo] =
        val actionable: {True} = True  #ctx.settings.rewrite.value.nonEmpty
        warnings = ArrayBuilder.make[MessageInfo]

        def warnAt(pos: SrcPos)(msg: UnusedSymbol, origin: String = Diagnostic.OriginWarning.NoOrigin): Unit =
            warnings.addOne((msg, pos, origin))

        infos = refInfos

        # non-local sym was target of assignment or has a sibling setter that was referenced
        def isMutated(sym: Symbol): Boolean =
            infos.asss(sym) or infos.refs(sym.owner.info.member(sym.name.asTermName.setterName).symbol)

        def checkPrivate(sym: Symbol, pos: SrcPos) =
            var w: Option[UnusedSymbol] := `None`
            if ctx.settings.WunusedHas.privates and not sym.isPrimaryConstructor and not sym.isOneOf(SelfName | Synthetic | CaseAccessor) and not sym.name.`is`(BodyRetainerName) and not sym.isSerializationSupport and not (sym.`is`(Mutable) and sym.isSetter and (sym.owner.`is`(Trait) or sym.owner.isAnonymousClass)) and not infos.nowarn(sym):  # tracks sym.underlyingSymbol sibling getter
                if sym.`is`(Mutable):
                    if isMutated(sym):
                        if not infos.hasRef(sym): w := Some(UnusedSymbol.privateVars)
                    else if not infos.hasRef(sym): w := Some(UnusedSymbol.privateMembers)
                    else: w := Some(UnusedSymbol.unsetPrivates)
                else if not infos.hasRef(sym): w := Some(UnusedSymbol.privateMembers)
            match w:
            case Some(w): if not sym.isAnnotated: warnAt(pos)(w)
            case `None`:
                if sym.isAnnotated and ctx.settings.WunusedHas.unused:
                    warnAt(pos)(UnusedSymbol.incorrectUnused(sym))

        def checkParam(sym: Symbol, pos: SrcPos) =
            var target: Symbol := sym  # if warning, the symbol which may be annotated; alias member for class parameter
            m = sym.owner

            def allowed =
                dd = defn
                m.isDeprecated or m.`is`(Synthetic) and not m.isAnonymousFunction or m.isAnnotated or sym.name.startsWith("_") or sym.info.isSingleton or m.isConstructor and m.owner.thisType.baseClasses.contains(defn.AnnotationClass)  # param of unused method  # convenient syntax to avoid needing @unused
                or sym.isErased
                # erased param may be unused by design

            def checkExplicit(): Option[UnusedSymbol] =
                # A class param is unused if its param accessor is unused.
                # (The class param is not assigned to a field until constructors.)
                # A local param accessor warns as a param; a private accessor as a private member.
                # Avoid warning for case class elements because they are aliased via unapply (i.e. may be extracted).
                if m.isPrimaryConstructor:
                    alias = m.owner.info.member(sym.name)
                    if alias.exists:
                        aliasSym = alias.symbol

                        warnable =
                            if aliasSym.`is`(Mutable): aliasSym.isAllOf(PrivateParamAccessor)
                            else: aliasSym.isAllOf(PrivateParamAccessor, butNot = CaseAccessor)

                        if warnable:
                            target := aliasSym
                            if aliasSym.`is`(Mutable):
                                if isMutated(aliasSym):
                                    if not infos.hasRef(aliasSym): return Some(UnusedSymbol.privateVars)
                                else if not infos.hasRef(aliasSym):
                                    if ctx.settings.WunusedHas.explicits: return Some(UnusedSymbol.explicitParams(aliasSym))
                                    else if ctx.settings.WunusedHas.privates: return Some(UnusedSymbol.privateMembers)
                                else: return Some(UnusedSymbol.unsetPrivates)
                            else if aliasSym.`is`(Local):
                                if ctx.settings.WunusedHas.explicits and not infos.hasRef(aliasSym) and not usedByDefaultGetter(sym, m):
                                    return Some(UnusedSymbol.explicitParams(aliasSym))
                            else if ctx.settings.WunusedHas.privates and not infos.hasRef(aliasSym) and not usedByDefaultGetter(sym, m):
                                return Some(UnusedSymbol.privateMembers)
                else if:
                    ctx.settings.WunusedHas.explicits and not infos.hasRef(sym) and not sym.`is`(Synthetic) and not:
                        sym.owner.`is`(ExtensionMethod) and m.paramSymss.dropWhile(_.exists(_.isTypeParam)).matchWith:
                            # param to setter is unused bc there is no field yet

                            case (h :: Nil) :: _: h == sym  # param is the extended receiver
                            case _: False
                    and not sym.name.isInstanceOf[DerivedName] and not ctx.platform.isMainMethod(m)
                    and not usedByDefaultGetter(sym, m)
                : return Some(UnusedSymbol.explicitParams(sym))
                `None`
            end checkExplicit

            # begin
            if not infos.skip(m) and not m.isEffectivelyOverride and not allowed:
                match checkExplicit():
                case Some(w): if not target.isAnnotated: warnAt(pos)(w)
                case `None`:
                    if target.isAnnotated and ctx.settings.WunusedHas.unused:
                        warnAt(pos)(UnusedSymbol.incorrectUnused(sym))
        end checkParam

        # does the param have an alias in a default arg method that is used?
        def usedByDefaultGetter(param: Symbol, meth: Symbol): Boolean =
            cls = if meth.isConstructor: meth.enclosingClass.companionModule else: meth.enclosingClass
            MethName = meth.name
            cls.info.decls.exists: d =>
                match d.name:
                case DefaultGetterName(MethName, _):
                    d.paramSymss.exists(_.exists(p => p.name == param.name and infos.refs(p)))
                case _: False

        def checkImplicit(sym: Symbol, pos: SrcPos) =
            var target: Symbol := sym  # if warning, the symbol which may be annotated; alias member for class parameter
            m = sym.owner
            def isAnonGivenDef: Boolean = m.isAllOf(Given | Method) and m.isSynthetic

            def allowed =
                dd = defn
                m.isDeprecated or m.`is`(Synthetic) or m.isAnnotated or sym.name.`is`(ContextFunctionParamName) or sym.info.dealias.typeSymbol.matchWith:  # param of unused method  # a ubiquitous parameter  # more ubiquity
                    case dd.DummyImplicitClass | dd.SubTypeClass | dd.SameTypeClass: True
                    case tps: tps.isMarkerTrait or #[ but consider NotGiven ]# tps.hasAnnotation(dd.LanguageFeatureMetaAnnot)  # no members to use; was only if sym.name.is(ContextBoundParamName)
                or sym.info.isSingleton or sym.info.dealias.isInstanceOf[RefinedType] or sym.isErased
                # DSL friendly
                # can't be expressed as a context bound
                # erased param is unused by design

            var w: Option[UnusedSymbol] := `None`
            if ctx.settings.WunusedHas.implicits and not infos.skip(m) and not m.isEffectivelyOverride and not isAnonGivenDef:
                if m.isPrimaryConstructor:
                    alias = m.owner.info.member(sym.name)
                    if alias.exists:
                        aliasSym = alias.symbol

                        checking =
                            aliasSym.isAllOf(PrivateParamAccessor, butNot = CaseAccessor)
                            or aliasSym.isAllOf(Protected | ParamAccessor, butNot = CaseAccessor) and m.owner.`is`(Given)

                        if checking:
                            target := aliasSym
                            if not infos.hasRef(alias.symbol) and not usedByDefaultGetter(sym, m) and not allowed:
                                w := Some(UnusedSymbol.implicitParams(aliasSym))
                else if not infos.hasRef(sym) and not usedByDefaultGetter(sym, m) and not allowed:
                    w := Some(UnusedSymbol.implicitParams(sym))
            match w:
            case Some(w): if not target.isAnnotated: warnAt(pos)(w)
            case _:
                if target.isAnnotated and ctx.settings.WunusedHas.unused and not isAnonGivenDef:
                    warnAt(pos)(UnusedSymbol.incorrectUnused(sym))

        def checkLocal(sym: Symbol, pos: SrcPos) =
            var w: Option[UnusedSymbol] := `None`
            if ctx.settings.WunusedHas.locals and not sym.isOneOf(InlineProxy | Synthetic):
                if sym.`is`(Mutable):
                    if infos.asss(sym):
                        if not infos.hasRef(sym): w := Some(UnusedSymbol.localVars)
                    else if not infos.hasRef(sym): w := Some(UnusedSymbol.localDefs)
                    else: w := Some(UnusedSymbol.unsetLocals)
                else if not infos.hasRef(sym): w := Some(UnusedSymbol.localDefs)
            match w:
            case Some(w): if not sym.isAnnotated: warnAt(pos)(w)
            case `None`:
                if sym.isAnnotated and ctx.settings.WunusedHas.unused:
                    warnAt(pos)(UnusedSymbol.incorrectUnused(sym))

        def checkPatvars() =
            # patvars in for comprehensions share the pos of where the name was introduced
            byPos =
                infos.pats.groupMap((sym, pos) => sym.srcPos.sourcePos.withSpan(sym.srcPos.span.toSynthetic))(_._1)

            for (pos, syms) in byPos:  # check unassigned var
                if pos.span.exists and not syms.exists(_.hasAnnotation(defn.UnusedAnnot)):
                    if not syms.exists(infos.refs(_)):
                        if not syms.exists(v => not v.isLocal and not v.`is`(Private) or infos.nowarn(v)):
                            warnAt(syms.head.namePos)(UnusedSymbol.patVars)
                    else if syms.exists(_.`is`(Mutable)):
                        sym =
                            #[ recover the original ]# if syms.size == 1: syms.head
                            else:
                                infos.pats.find((s, p) => syms.contains(s) and not p.span.isSynthetic).map(_._1).getOrElse:
                                    syms.head

                        if sym.`is`(Mutable) and not infos.asss(sym):
                            if sym.isLocalToBlock: warnAt(sym.namePos)(UnusedSymbol.unsetLocals)
                            else if sym.`is`(Private): warnAt(sym.namePos)(UnusedSymbol.unsetPrivates)

        def checkImports() =
            from scala.jdk.CollectionConverters import witness *
            type ImpSel = (Import, ImportSelector)
            def isUsed(sel: ImportSelector): Boolean = infos.sels.containsKey(sel)

            def warnImport(warnable: ImpSel, actions: List[CodeAction] = Nil): Unit =
                val (imp, sel) = warnable
                msg = UnusedSymbol.imports(actions)
                # example collection.mutable.{Map as MutMap}
                origin = cpy.Import(imp)(imp.expr, List(sel)).show(using ctx.withoutColors).stripPrefix("import ")
                warnAt(sel.srcPos)(msg, origin)

            if not actionable:
                for imp in infos.imps.keySet.nn.asScala:
                    for sel in imp.selectors:
                        if not isUsed(sel): warnImport((imp, sel))
            else:
                # If the rest of the line is blank, include it in the final edit position. (Delete trailing whitespace.)
                # If for deletion, and the prefix of the line is also blank, then include that, too. (Del blank line.)
                # If deleting a blank line and surrounded by blank lines, remove an adjoining blank line.
                def editPosAt(srcPos: SrcPos, forDeletion: Boolean): SrcPos =
                    start = srcPos.span.start
                    end = srcPos.span.end
                    content = srcPos.sourcePos.source.textContent()
                    prev = content.lastIndexWhere(c => not isWhitespace(c), end = start - 1)
                    emptyLeft = prev < 0 or isLineBreakChar(content(prev))
                    next = content.indexWhere(c => not isWhitespace(c), `from` = end)
                    emptyRight = next < 0 or isLineBreakChar(content(next))
                    deleteLine = emptyLeft and emptyRight and forDeletion
                    bump = if (deleteLine): 1 else: 0  # todo improve to include offset of next line, endline + 1
                    p0 = srcPos.span
                    p1 = if (next >= 0 and emptyRight): p0.withEnd(next + bump) else: p0

                    p2 =
                        if deleteLine:
                            var newStart := prev + 1
                            if srcPos.line > 1:
                                source = srcPos.sourcePos.source
                                from .source import lineToOffset, lineToOffsetOpt, offsetToLine
                                startLine = offsetToLine(start)
                                endLine = offsetToLine(end)
                                preceding = lineToOffset(startLine - 1)
                                match lineToOffsetOpt(endLine + 2):
                                case Some(succeeding) if lineToOffset(startLine) - preceding == 1 and succeeding - end == 2:
                                    newStart := preceding
                                case _: ()
                            p1.withStart(newStart)
                        else: p1

                    srcPos.sourcePos.withSpan(p2)

                def actionsOf(actions: *(SrcPos, String)): List[CodeAction] =
                    patches = actions.map((srcPos, replacement) => ActionPatch(srcPos.sourcePos, replacement)).toList
                    List(CodeAction(title = "unused import", description = Some("remove import"), patches))

                def replace(editPos: SrcPos)(replacement: String): List[CodeAction] =
                    actionsOf((editPos, replacement))

                def deletion(editPos: SrcPos): List[CodeAction] = actionsOf((editPos, ""))

                def textFor(impsel: ImpSel): String =
                    val (imp, sel) = impsel
                    content = imp.srcPos.sourcePos.source.textContent()
                    def textAt(pos: SrcPos) = content.substring(pos.span.start, pos.span.end)
                    qual = textAt(imp.expr.srcPos)  # keep original
                    selector = textAt(sel.srcPos)  # keep original
                    s"{qual}.{selector}"  # don't succumb to vagaries of show

                # begin actionable
                sortedImps =  # extra caution
                    infos.imps.keySet.nn.asScala.filter(_.srcPos.span.exists).toArray.sortBy(_.srcPos.span.point)
                # sorted by pos, not sort in place

                var index := 0
                while index < sortedImps.length:
                    nextImport = sortedImps.indexSatisfying(`from` = index + 1)(_.isPrimaryClause)  # next import statement
                    if sortedImps.indexSatisfying(`from` = index, until = nextImport)(imp => imp.selectors.exists(not isUsed(_))) < nextImport:  # check if any selector in statement was unused
                        # if no usable selectors in the import statement, delete it entirely.
                        # if there is exactly one usable selector, then replace with just that selector (i.e., format it).
                        # else for each clause, delete it or format one selector or delete unused selectors.
                        # To delete a comma separated item, delete start-to-start, but for last item delete a preceding comma.
                        # Reminder that first clause span includes the keyword, so delete point-to-start instead.
                        existing = sortedImps.slice(index, nextImport)
                        val (keeping, deleting) =
                            existing.iterator.flatMap(imp => imp.selectors.map(x => (imp, x))).toList.partition: (imp, sel) =>
                                isUsed(sel)
                        if keeping.isEmpty:
                            editPos =
                                existing.head.srcPos.sourcePos.withSpan:
                                    Span(start = existing.head.srcPos.span.start, end = existing.last.srcPos.span.end)

                            deleting.init.foreach(warnImport(_))
                            warnImport(deleting.last, deletion(editPosAt(editPos, forDeletion = True)))
                        else if keeping.lengthIs == 1:
                            editPos =
                                existing.head.srcPos.sourcePos.withSpan:
                                    Span(start = existing.head.srcPos.span.start, end = existing.last.srcPos.span.end)

                            deleting.init.foreach(warnImport(_))
                            text = s"import {textFor(keeping.head)}"
                            warnImport(deleting.last, replace(editPosAt(editPos, forDeletion = False))(text))
                        else:
                            lostClauses = existing.iterator.filter(imp => not keeping.exists((i, _) => imp `eq` i)).toList
                            for imp in lostClauses:
                                actions =
                                    if imp == existing.last:
                                        content = imp.srcPos.sourcePos.source.textContent()
                                        prev = existing.lastIndexWhere(i0 => keeping.exists((i, _) => i == i0))
                                        comma = content.indexOf(c',', #[fromIndex =]# existing(prev).srcPos.span.end)

                                        commaPos =
                                            imp.srcPos.sourcePos.withSpan(Span(start = comma, end = existing(prev + 1).srcPos.span.start))

                                        srcPos = imp.srcPos
                                        editPos = srcPos.sourcePos.withSpan(#[ exclude keyword ]# srcPos.span.withStart(srcPos.span.point))
                                        actionsOf((commaPos, ""), (editPos, ""))
                                    else:
                                        impIndex = existing.indexOf(imp)

                                        editPos =
                                            imp.srcPos.sourcePos.withSpan:
                                                #[ exclude keyword ]# Span(start = imp.srcPos.span.point, end = existing(impIndex + 1).srcPos.span.start)

                                        deletion(editPos)

                                imp.selectors.init.foreach(sel => warnImport((imp, sel)))
                                warnImport((imp, imp.selectors.last), actions)
                            singletons = existing.iterator.filter(imp => keeping.count((i, _) => imp `eq` i) == 1).toList
                            var seen := List.empty[Import]
                            for impsel in deleting:
                                val (imp, sel) = impsel
                                if singletons.contains(imp):
                                    if seen.contains(imp): warnImport(impsel)
                                    else:
                                        seen ::= imp

                                        editPos =
                                            imp.srcPos.sourcePos.withSpan(Span(start = imp.srcPos.span.point, end = imp.srcPos.span.end))
                                        # exclude keyword

                                        text = textFor(keeping.find((i, _) => imp `eq` i).get)
                                        warnImport(impsel, replace(editPosAt(editPos, forDeletion = False))(text))
                                else if not lostClauses.contains(imp):
                                    actions =
                                        if sel == imp.selectors.last:
                                            content = sel.srcPos.sourcePos.source.textContent()
                                            prev = imp.selectors.lastIndexWhere(s0 => keeping.exists((_, s) => s == s0))
                                            comma = content.indexOf(c',', #[fromIndex =]# imp.selectors(prev).srcPos.span.end)

                                            commaPos =
                                                sel.srcPos.sourcePos.withSpan(Span(start = comma, end = imp.selectors(prev + 1).srcPos.span.start))

                                            editPos = sel.srcPos
                                            actionsOf((commaPos, ""), (editPos, ""))
                                        else:
                                            selIndex = imp.selectors.indexOf(sel)

                                            editPos =
                                                sel.srcPos.sourcePos.withSpan:
                                                    sel.srcPos.span.withEnd(imp.selectors(selIndex + 1).srcPos.span.start)

                                            deletion(editPos)

                                    warnImport(impsel, actions)
                    index := nextImport

        # begin
        for (sym, pos) in infos.defs.iterator:
            if sym.isEffectivelyPrivate: checkPrivate(sym, pos)
            else if sym.`is`(Param, butNot = Given | Implicit): checkParam(sym, pos)
            else if sym.`is`(Param): #[ Given | Implicit ]# checkImplicit(sym, pos)
            else if sym.isLocalToBlock: if infos.untupled(sym): checkParam(sym, pos) else: checkLocal(sym, pos)
        if ctx.settings.WunusedHas.patvars: checkPatvars()
        if ctx.settings.WunusedHas.imports or ctx.settings.WunusedHas.strictNoImplicitWarn: checkImports()

        def sortOrder(msgInfo: MessageInfo): Int =
            srcPos = msgInfo._2
            if srcPos.span.exists: srcPos.span.point else: 0

        warnings.result().sortBy(sortOrder)
    end warnings

    # Specific exclusions
    def ignoreTree(tree: Tree): Boolean = tree.hasAttachment(ForArtifact) or tree.hasAttachment(Ignore)

    # The RHS of a def is too trivial to warn about unused params, e.g. def f(x: Int) = ???
    def isUnconsuming(rhs: Tree)(using Context): Boolean =  # compiletime.error  # 42
        rhs.symbol == defn.Predef_undefined or rhs.tpe =:= defn.NothingType or rhs.isInstanceOf[Literal] or rhs.tpe.matchWith:
            case ConstantType(_): True
            case (tp: TermRef): tp.underlying.classSymbol.`is`(Module)  # Scala 2 SingleType
            case _: False
        or rhs.matchWith:
            #|| isPurePath(rhs) // a bit strong

            case Block((DefDef(anonfun, paramss, _, _) as dd) :: Nil, Closure(Nil, Ident(nm), _)):  # isAnonymousFunctionName(anonfun)
                anonfun == nm and paramss.matchWith:
                    case (ValDef(contextual, _, _) :: Nil) :: Nil: contextual.`is`(ContextFunctionParamName) and isUnconsuming(dd.rhs)  # rhs was wrapped in a context function
                    case _: False
            case Block(Nil, Literal(u)): u.tpe =:= defn.UnitType  # def f(x: X) = {}
            case This(_): True
            case Ident(_): rhs.symbol.`is`(ParamAccessor)
            case Typed(rhs, _): isUnconsuming(rhs)
            case _: False

    def allowVariableBindings(ok: List[Name], args: List[Tree]): Unit =
        ok.zip(args).foreach:
            case (param, Bind(p, _) as arg) if param == p: arg.withAttachment(NoWarn, ())
            case _: ()

    # NoWarn Binds if the name matches a "canonical" name, e.g. case element name
    val nowarner =
        new TreeTraverser:
            def traverse(tree: Tree)(using Context) =
                match tree:
                case UnApply(fun, _, args):
                    unapplied = tree.tpe.finalResultType.dealias.typeSymbol
                    if unapplied.`is`(CaseClass):
                        allowVariableBindings(unapplied.primaryConstructor.info.firstParamNames, args)
                    else if fun.symbol == defn.PairClass_unapply:
                        ok =
                            match fun.symbol.info:
                            case PolyType(tycon, MethodTpe(_, _, AppliedType(_, tprefs))):
                                tprefs.collect:
                                    case (ref: TypeParamRef): termName(ref.binder.paramNames(ref.paramNum).toString.toLowerCase)
                            case _: Nil

                        allowVariableBindings(ok, args)
                    else if fun.symbol == defn.TypeTest_unapply: ()
                    else if unapplied.exists and unapplied.owner == defn.Quotes_reflectModule:
                        # just recurse into args

                        # cheapy search for parameter names via java reflection of Trees
                        # in lieu of drilling into requiredClass("scala.quoted.runtime.impl.QuotesImpl")
                        # ...member("reflect")...member(unapplied.name.toTypeName)
                        # with aliases into requiredModule("dotty.tools.dotc.ast.tpd")
                        implName = s"dotty.tools.dotc.ast.Trees${unapplied.name}"
                        try:
                            clz = Class.forName(implName)  # TODO improve to use class path or reflect
                            ok = clz.getConstructors.head.getParameters.map(p => termName(p.getName)).toList.init
                            allowVariableBindings(ok, args)
                        except ClassNotFoundException: ()
                    args.foreach(traverse)
                case tree: traverseChildren(tree)

    # NoWarn members in tree that correspond to refinements; currently uses only names.
    def relax(tree: Tree, tpe: Type)(using Context): Unit =
        def refinements(tpe: Type, names: List[Name]): List[Name] =
            match tpe:
            case RefinedType(parent, refinedName, refinedInfo): refinedName :: refinements(parent, names)
            case _: names

        refinedNames = refinements(tpe, Nil)
        if not refinedNames.isEmpty:
            names = refinedNames.toSet

            relaxer =
                new TreeTraverser:
                    def traverse(tree: Tree)(using Context) =
                        match tree:
                        case (tree: NamedDefTree) if names(tree.name): tree.withAttachment(NoWarn, ())
                        case _: ()
                        traverseChildren(tree)

            relaxer.traverse(tree)

    def ignoreArgsOfSelfConstruction(tree: Apply, ctor: Symbol)(using Context): Unit =
        pars = ctor.denot.paramSymss.flatten.iterator.filter(_.isTerm)
        args = allTermArguments(tree)
        for (par, arg) in pars.zip(args):
            if arg.symbol.`is`(ParamAccessor) and arg.symbol.name == par.name and arg.symbol.owner == ctor.owner:
                arg.putAttachment(Ignore, ())

    extension (nm: Name):
        inline def exists(p: Name => Boolean): Boolean = nm.ne(nme.NO_NAME) and p(nm)
        inline def isWildcard: Boolean = nm == nme.WILDCARD or nm.`is`(WildcardParamName)

    extension (tp: Type)(using Context):
        def importPrefix: Type =
            match tp:
            case (tp: NamedType): tp.prefix
            case (tp: ClassInfo): tp.prefix
            case (tp: TypeProxy): tp.superType.normalizedPrefix
            case _: NoType

        def underlyingPrefix: Type =
            match tp:
            case (tp: NamedType): tp.prefix
            case (tp: ClassInfo): tp.prefix
            case (tp: TypeProxy): tp.underlying.underlyingPrefix
            case _: NoType

        def skipPackageObject: Type = if tp.typeSymbol.isPackageObject: tp.underlyingPrefix else: tp

        def underlying: Type =
            match tp:
            case (tp: TypeProxy): tp.underlying
            case _: tp

    private val serializationNames: Set[TermName] =
        Set("readResolve", "readObject", "readObjectNoData", "writeObject", "writeReplace").map(termName(_))

    extension (sym: Symbol)(using Context):
        def isSerializationSupport: Boolean =
            sym.`is`(Method) and serializationNames(sym.name.toTermName) and sym.owner.isClass
            and sym.owner.derivesFrom(defn.JavaSerializableClass)

        def isMarkerTrait: Boolean =
            sym.info.hiBound.resultType.allMembers.forall: d =>
                m = d.symbol
                not m.isTerm or m.isSelfSym
                or m.`is`(Method) and (m.owner == defn.AnyClass or m.owner == defn.ObjectClass)

        def isEffectivelyPrivate: Boolean =
            sym.`is`(Private, butNot = ParamAccessor)
            or sym.owner.isAnonymousClass and not sym.isEffectivelyOverride

        def isEffectivelyOverride: Boolean =  # inline allOverriddenSymbols using owner.info or thisType
            sym.`is`(Override) or sym.canMatchInheritedSymbols and:
                owner = sym.owner.asClass
                base = if owner.classInfo.selfInfo != NoType: owner.thisType else: owner.info
                base.baseClasses.drop(1).iterator.exists: bc =>
                    if bc == defn.PolyFunctionClass: sym.name == nme.apply
                    else: sym.overriddenSymbol(inClass = bc, siteClass = owner).exists

        def isAnnotated: Boolean = sym.hasAnnotation(defn.UnusedAnnot)
        # pick the symbol the user wrote for purposes of tracking
        inline def userSymbol: Symbol = if sym.denot.`is`(ModuleClass): sym.denot.companionModule else: sym

        # reconstitute a range pos from the symbol's pos, which is its start
        def namePos: SrcPos =
            sym.srcPos.sourcePos.withSpan:
                span = sym.span
                Span(span.start, span.start + sym.name.length)

    extension (sel: ImportSelector):
        def boundTpe: Type =
            match sel.bound:
            case untpd.TypedSplice(tree): tree.tpe
            case _: NoType

    extension (imp: Import)(using Context):
        def isPrimaryClause: Boolean =
            """ Is it the first import clause in a statement? `a.x` in `import a.x, b.{y, z}`"""
            imp.srcPos.span.pointDelta > 0
        # primary clause starts at `import` keyword with point at clause proper

        def isGeneratedByEnum: Boolean =
            """ Generated import of cases from enum companion."""
            imp.symbol.exists and imp.symbol.owner.`is`(Enum, butNot = Case)

        def isCompiletimeTesting: Boolean =
            """ No mechanism for detection yet."""
            imp.expr.symbol == defn.CompiletimeTestingPackage
        #.moduleClass

    extension (pos: SrcPos):
        def isZeroExtentSynthetic: Boolean = pos.span.isSynthetic and pos.span.isZeroExtent
        def isSynthetic: Boolean = pos.span.isSynthetic and pos.span.exists

        def isUserCode(using Context): Boolean =
            inlineds = enclosingInlineds  # per current context
            inlineds.isEmpty or inlineds.exists(_.srcPos.sourcePos.contains(pos.sourcePos))  # include intermediate inlinings or quotes

    # returns `until` if not satisfied
    extension [A <: AnyRef](arr: Array[A]):
        def indexSatisfying(`from`: Int, until: Int = arr.length)(p: A => Boolean): Int =
            var i := `from`
            while i < until and not p(arr(i)): i += 1
            i
end CheckUnused
