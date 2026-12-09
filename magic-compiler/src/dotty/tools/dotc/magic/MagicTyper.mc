# package dotty.tools
# package dotc
# package magic
from .core import *
from .core.TypeErrors import TypeError
from .ast import *
from .ast.Desugar import desugar
from .Trees import *
from .Constants import *
from .StdNames import *
from .Scopes import *
from .Denotations import *
from .Contexts import *
from .Symbols import *
from .Types import *
from .SymDenotations import *
from .Annotations import *
from .Names import *
from .NameOps import *
from .NameKinds import *
from .NamerOps import *
from .ContextOps import *
from .Flags import *
from .typer import *
from .ProtoTypes import *
from .Decorators import *
from .annotation import constructorOnly
from .util.Stats import *
from .config.Printers import typr
from .typer import *
from .typer.Inferencing import *
from .reporting import *
from .reporting.messages import AmbiguousReference, MissingIdent
from .ErrorReporting import *
from scala.collection import mutable
from .util import SrcPos
from .annotation import tailrec
from .backend.sjs import JSDefinitions
from .util import Property

object MagicTyper:
    from .Typer import BindingPrec

    private val CaughtExeption: Property.Key[Symbol] = Property.Key()
    """ The closest enclosing caught exception binder"""

    private val disabledPredefConversionNames: Set[Name] =
        Set("tuple2ToZippedOps".toTermName, "tuple3ToZippedOps".toTermName)

    case class BindingKind(prec: Typer.BindingPrec, priority: Int, isImport: Boolean = False):
        def exists = priority != 0
        def isExplicit = priority == 3

    val NothingBound = BindingKind(BindingPrec.NothingBound, 0)
    val InPackage = BindingKind(BindingPrec.PackageClause, 1)
    val WildImport = BindingKind(BindingPrec.WildImport, 1, isImport = True)
    val NamedImport = BindingKind(BindingPrec.NamedImport, 3, isImport = True)
    val Inheritance = BindingKind(BindingPrec.Inheritance, 2)
    val Definition = BindingKind(BindingPrec.Definition, 3)

    class TopLevelNameCache:
        """ A class to cache toplevel names visible for name resolution once the
            definitions of the top level objects have been looked up. Used as an
            optimization to avoid fruitless traversals of top-level imports for
            ruling out conflicts with definitions from inner scopes.
        """
        private[MagicTyper] var topCtx: Context := NoContext
        private[MagicTyper] val defined: mutable.Set[TermName] = mutable.Set()

    private def isNumericConversion(conv: Symbol)(using Context): Boolean =
        numericClasses = defn.ScalaExtendedNumericClasses()
        numericClasses.contains(conv.maybeOwner.companionClass)
        and numericClasses.contains(conv.info.finalResultType.classSymbol)

    private def isStdlibConversion(conv: Symbol)(using Context): Boolean =
        """ Is `conv` a conversion defined in the standard library, in package `scala` or one of
            its subpackages? Such conversions are extension methods in an older style, which
            user code can't add to. Deprecated conversions are excluded.
        """
        conv.ownersIterator.contains(defn.ScalaPackageClass) and not conv.hasAnnotation(defn.DeprecatedAnnot)
        and not disabledPredefConversionNames.contains(conv.name)

    private def conversionOf(ref: TermRef)(using Context): Symbol =
        """ The conversion referred to by `ref`: the symbol of `ref` if it is a given or
            implicit, otherwise the conversion instance whose `apply` method `ref` is.
        """
        sym = ref.symbol
        if sym.isOneOf(GivenOrImplicit): sym else: ref.prefix.termSymbol.orElse(sym.owner)

    def isApplicableConversion(ref: Type, expected: Type)(using Context): Boolean =
        """ Can the conversion `ref` be applied for expected type `expected`? This is the case
            if `expected` is an into type, or the conversion is a numeric widening or comes
            from the standard library.
        """
        expected.isConversionTargetType or ref.matchWith:
            case (ref: TermRef):
                conv = conversionOf(ref)
                isNumericConversion(conv) or isStdlibConversion(conv)
            case _: True

    def withoutInapplicableConversions(cands: List[Implicits.Candidate], resType: Type, excluded: mutable.ListBuffer[TermRef])(using Context): List[Implicits.Candidate] =
        """ The candidates `cands` of a search for a view to `resType`, without the conversions
            that are not applicable for `resType`. If such a candidate is also an extension,
            it is kept as an extension only.
            The inapplicable conversions are added to the `excluded` buffer.
        """
        cands.mapConserve: cand =>
            if not cand.isConversion or isApplicableConversion(cand.ref, resType): cand
            else:
                excluded += cand.ref
                cand.copy(kind = cand.kind & ~Implicits.Candidate.Conversion)
        .filterConserve(_.kind != Implicits.Candidate.`None`)

class MagicTyper(nestingLevel: Int = 0, topNames: MagicTyper.TopLevelNameCache = TopLevelNameCache()) extends Typer(nestingLevel):
    from .MagicTyper import *
    from .Typer import *
    from .tpd import cpy as _, *
    from .untpd import cpy
    override open def newLikeThis(nestingLevel: Int): Typer = MagicTyper(nestingLevel, topNames)

    override protected def defaultWholeNumber(digits: String, radix: Int)(using Context): Constant =
        """ Magic has no `L` suffix for long literals. A whole number literal that
            does not fit in an `Int` is a `Long` instead, unless the expected type
            determines its type.
        """
        from scala.util.FromDigits import *
        try: super.defaultWholeNumber(digits, radix)
        except NumberTooLarge: Constant(longFromDigits(digits, radix))

    private var unimported: Set[Symbol] := Set.empty
    """ A temporary data item valid for a single `findRef`:
        The set of all root import symbols that have been
        encountered as a qualifier of an import so far.
        Note: It would be more proper to move importedFromRoot into typedIdent.
        We should check that this has no performance degradation, however.
    """

    private def allTopLevelNames(using Context): collection.Set[TermName] =
        """ The names introduced by-named imports in scopes outside the toplevel module
            or owned by the toplevel module, plus the name of the toplevel module itself.
        """
        assert(ctx.owner.isTopLevelClass)
        if topNames.topCtx is not ctx:
            topNames.topCtx := ctx
            topNames.defined.clear()
            topNames.defined += ctx.owner.name.toTermName
            var curCtx := ctx
            while curCtx.scope is not EmptyScope:
                curImport = curCtx.importInfoIfImportContext
                if curImport != None: for sel in curImport.selectors: topNames.defined += sel.rename.toTermName
                curCtx := curCtx.outer
        topNames.defined

    private def resolve(name: Name, required: FlagSet, excluded: FlagSet, pos: SrcPos, extMethod: Boolean = False)(using Context): Type =
        """ Find the type of an identifier with given `name` in given context `ctx`.
             @param name       the name of the identifier
             @param required   flags the result's symbol must have
             @param excluded   flags the result's symbol must not have
             @param pos        indicates position to use for error reporting
             @param extMethod  true if `resolve` is called from an expansion of
                               an extension method, i.e. when `e.m` is expanded to `m(e)` and
                               a reference for `m` is searched.
        """
        from .BindingKind import *
        refctx = ctx

        def qualifies(denot: Denotation): Boolean =
            """ A symbol qualifies if it really exists and is not a package class.
                Package classes are part of their parent's scope, because otherwise
                we could not reload them via `_.member`. On the other hand, accessing a
                package as a type from source is always an error.
            """
            reallyExists(denot) and not denot.symbol.`is`(PackageClass)

        def isNewScope(ctx1: Context, ctx2: Context) =
            """ Can this scope contain new definitions relative to lastCtx, the context
                immediately nested in it? This is the first context where either
                the scope or the owner changes.
            """
            (ctx1.scope is EmptyScope) or (ctx1.scope is not ctx2.scope) or (ctx1.owner is not ctx2.owner)

        def selection(imp: ImportInfo, name: Name): Type =
            """ Select import with given name"""
            match imp.importSym.info:
            case ImportType(expr):
                pre = expr.tpe

                def findMember(excluded: FlagSet) =
                    if ctx.isJava: ctx.javaFindMember(name, pre, lookInCompanion = True, required, excluded)
                    else: pre.memberBasedOnFlags(name, required, excluded)

                denot0 = findMember(excluded)
                var accessibleDenot := denot0.accessibleFrom(pre)(using refctx)
                # Pass refctx so that any errors are reported in the context of the
                # reference instead of the context of the import scope
                if not accessibleDenot.exists and denot0.hasAltWith(_.symbol.`is`(Private)):
                    # Tricky case where when selecting a member we find a private definition
                    # first, which is not accessible, but which shadows another definition.
                    # In this case, select by not looking at private members at all.
                    accessibleDenot := findMember(excluded | Private).accessibleFrom(pre)(using refctx)
                if accessibleDenot.exists:
                    def isScalaJsPseudoUnion =
                        accessibleDenot.name == tpnme.raw.BAR and ctx.settings.scalajs.value
                        and accessibleDenot.symbol == JSDefinitions.jsdefn.PseudoUnionClass

                    # Just like Scala2Unpickler reinterprets Scala.js pseudo-unions
                    # as real union types, we want references to `A | B` in sources
                    # to be typed as a real union even if `js.|` has been imported,
                    # so we ignore that import.
                    if reallyExists(accessibleDenot) and not isScalaJsPseudoUnion:
                        if unimported.isEmpty or not unimported.contains(pre.termSymbol):
                            return pre.select(name, accessibleDenot).makePackageObjPrefixExplicit
            case _: if imp.importSym.isCompleting: report.warning(i"cyclic {imp.importSym}, ignored", pos)
            NoType

        def namedImportRef(imp: ImportInfo)(using Context): Type =
            """ The type representing a named import with enclosing name when imported
                from given `site` and `selectors`.
            """
            termName = name.toTermName

            def recur(selectors: List[untpd.ImportSelector]): Type =
                match selectors:
                case selector :: rest:
                    def checkUnambiguous(found: Type) =
                        other = recur(selectors.tail)
                        if other.exists and found.exists and found != other:
                            report.error(em"reference to `{name}` is ambiguous; it is imported twice", pos)
                        found

                    if selector.rename == termName and not selector.isUnimport:
                        memberName =
                            if selector.name == termName: name
                            else if name.isTypeName: selector.name.toTypeName
                            else: selector.name

                        checkUnambiguous(selection(imp, memberName))
                    else: recur(rest)
                case nil: NoType

            recur(imp.selectors)

        def wildImportRef(imp: ImportInfo)(using Context): Type =
            """ The type representing a wildcard import with enclosing name when imported
                from given import info
            """
            if not imp.importSym.isCompleting and imp.isWildcardImport and not imp.excluded.contains(name.toTermName) and name != nme.CONSTRUCTOR:
                selection(imp, name)
            else: NoType

        def isSelfDenot(denot: Denotation)(using Context) =
            """ Is `denot` the denotation of a self symbol?"""
            match denot:
            case (denot: SymDenotation): denot.`is`(SelfName)
            case _: False

        def isInherited(denot: Denotation, curOwner: Symbol) =
            """ Does reference `tp` refer only to inherited symbols?"""
            def isCurrent(mbr: SingleDenotation): Boolean =
                not mbr.symbol.exists or mbr.symbol.owner == curOwner

            curOwner.isClass and denot.matchWith:
                case (denot: SingleDenotation): not isCurrent(denot)
                case denot: not denot.hasAltWith(isCurrent)

        def ambiguous(newFound: Type, newPrec: BindingKind, found: Type, foundPrec: BindingKind, foundCtx: Context)(using Context): Unit =
            if not TypeComparer.isSameRef(newFound, found):
                report.error(
                    AmbiguousReference(name, newPrec.prec, foundPrec.prec, foundCtx, isExtension = newFound.termSymbol.`is`(ExtensionMethod) and found.termSymbol.`is`(ExtensionMethod)),
                    pos
                )

        def join(ref1: Type, ref2: Type) =
            if TypeComparer.isSameRef(ref1, ref2): ref1 else: OrType(ref1, ref2, soft = False)

        @tailrec def loop(scopeCtx: Context, prev: Type, prevKind: BindingKind, prevCtx: Context): Type =
            """ The main name resolution loop. (tail-)recursive instances searches one scope.
                The scope might have matching definitions or imports.

                @param scopeCtx    The context for the scope to search next.
                @param prev        A reference type that was found in a more deeply nested scope,
                                   or else `NoType` if nothing was found yet.
                @param prevKind    The binding kind of the previously found result,
                                   or else `NothingBound` if nothing was found yet.
                @param prevCtx     The context in which the previous result was found,
                                   or else `NoContext` if nothing was found yet.
            """
            var curCtx: Context := scopeCtx
            witness def given_Context[Dummy_so_its_a_Def]: Context = curCtx
            var found: Type := prev
            var foundKind := prevKind
            var foundCtx := prevCtx
            inline def foundHere = foundCtx is not prevCtx

            inline def disambiguate(newFound: Type, newKind: BindingKind): Unit =
                assert(newKind.exists)
                if newKind.priority > foundKind.priority:  # outer beats inner
                    if foundKind.exists and not foundHere: ambiguous(newFound, newKind, found, foundKind, foundCtx)
                    else:
                        found := newFound
                        foundKind := newKind
                        foundCtx := curCtx
                else if newKind.priority == foundKind.priority and foundHere:
                    ambiguous(newFound, newKind, found, foundKind, foundCtx)
                # conflicting in same scope

            # otherwise, we have same or lower priority in outer scope -> stay with found

            if scopeCtx.scope is EmptyScope: return found
            # Lookup definition
            defDenot = curCtx.denotNamed(name, required, excluded)
            if qualifies(defDenot):
                curOwner = curCtx.owner

                found =
                    if isSelfDenot(defDenot): curOwner.enclosingClass.thisType
                    else:
                        effectiveOwner =
                            if curOwner.isTerm and defDenot.symbol.maybeOwner.isType:
                                # Don't mix NoPrefix and thisType prefixes, since type comparer
                                # would not detect types to be compatible.
                                defDenot.symbol.owner
                            else: curOwner

                        effectiveOwner.thisType.select(name, defDenot)

                foundPrec =
                    match found:
                    case (found: NamedType):
                        if isInherited(found.denot, curOwner): Inheritance
                        else:
                            foundFile = found.symbol.associatedFile
                            if foundFile != None and foundFile != ctx.source.file: InPackage else: Definition
                    case _: Definition

                disambiguate(found, foundPrec)
            if found.exists and not foundHere and not extMethod and curCtx.owner.isTopLevelClass and not allTopLevelNames.contains(name.toTermName):
                # we have found something before coming into the scope
                # of the toplevel class, which would trump all following
                # results since we will not see an explicit result anymore.
                return found
            # Search named imports and populate unimported
            while:
                curImport = curCtx.importInfoIfImportContext
                if curImport != None:
                    namedImp = namedImportRef(curImport)
                    if namedImp.exists:
                        if extMethod and foundKind == NamedImport: found := join(found, namedImp)
                        else: disambiguate(namedImp, NamedImport)
                curCtx := curCtx.outer
                not isNewScope(curCtx, scopeCtx)
            : ()
            if foundKind == Definition or foundKind == NamedImport and not extMethod:
                # highest priority, return found
                found
            else:
                if not foundKind.exists or not foundKind.isExplicit and foundHere:  # e.g. inherited in same scope
                    # Search wildcard imports
                    curCtx := scopeCtx
                    while:
                        curImport = curCtx.importInfoIfImportContext
                        if curImport != None:
                            wildImp = wildImportRef(curImport)
                            if wildImp.exists:
                                if extMethod and foundKind == WildImport: found := join(found, wildImp)
                                else:
                                    disambiguate(wildImp, WildImport)
                                    if curImport.isRootImport: return found
                            if curImport.unimported.exists: unimported += curImport.unimported
                        curCtx := curCtx.outer
                        not isNewScope(curCtx, scopeCtx)
                    : ()
                loop(curCtx, found, foundKind, foundCtx)
        end loop

        savedUnimported = unimported
        unimported := Set.empty
        try: loop(ctx, NoType, NothingBound, NoContext)
        finally: unimported := savedUnimported
    end resolve

    override open def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
        """ Attribute an identifier consisting of a simple name or wildcard

            @param tree      The tree representing the identifier.
            Transformations: (1) Prefix class members with this.
                             (2) Change imported symbols to selections.
                             (3) Change pattern Idents id (but not wildcards) to id @ _
        """
        record("typedIdent")
        name = tree.name

        def kind =
            if name.isTermName: if ctx.mode.`is`(Mode.InCaptureSet): "capability " else: "" else: "type "

        typr.println(s"typed ident {kind}{name} in {ctx.owner}")
        if ctx.mode.`is`(Mode.Pattern):
            if name == nme.WILDCARD: return tree.withType(pt)
            if name == tpnme.WILDCARD: return tree.withType(defn.AnyType)
            if untpd.isVarPattern(tree) and name.isTermName: return typed(desugar.patternVar(tree), pt)
        # Shortcut for the root package, this is not just a performance
        # optimization, it also avoids forcing imports thus potentially avoiding
        # cyclic references.
        if name == nme.ROOTPKG: return checkLegalValue(tree.withType(defn.RootPackage.termRef), pt)
        rawType = resolve(name, EmptyFlags, EmptyFlags, tree.srcPos)

        def setType(ownType: Type): Tree =
            tree1 =
                match ownType:
                case (ownType: NamedType) if not prefixIsElidable(ownType):
                    ref(ownType).withSpan(tree.span).withAttachmentsFrom(tree)
                case _:
                    def isScalaModuleRef =
                        match ownType:
                        case (moduleRef: TypeRef) if moduleRef.symbol.`is`(ModuleClass, butNot = JavaDefined): True
                        case _: False

                    if ctx.isJava and isScalaModuleRef: cpy.Ident(tree)(tree.name.unmangleClassName).withType(ownType)
                    else: tree.withType(ownType)

            checkLegalValue(toNotNullTermRef(tree1, pt), pt)

        # extensionParam
        def leadParamOf(m: SymDenotation): Symbol =
            def leadParam(paramss: List[List[Symbol]]): Symbol =
                match paramss:
                case (param :: _) :: paramss if param.isType: leadParam(paramss)
                case _ :: (param :: Nil) :: _ if m.name.isRightAssocOperatorName: param
                case (param :: Nil) :: _: param
                case _: NoSymbol

            leadParam(m.rawParamss)

        if ctx.mode.`is`(Mode.InExtensionMethod):
            match rawType:
            case (rawType: TermRef) if rawType.denot.hasAltWith(_.symbol.`is`(ExtensionMethod)) and not pt.isExtensionApplyProto:
                xmethod = ctx.owner.enclosingExtensionMethod
                xparam = leadParamOf(xmethod)
                if rawType.denot.hasAltWith(alt => alt.symbol.`is`(ExtensionMethod) and alt.symbol.extensionParam.span == xparam.span):  # forces alt.symbol (which might be xmethod)
                    return typed(untpd.cpy.Select(tree)(untpd.ref(xparam), name), pt)
            case _: ()
        if rawType.exists: setType(ensureAccessible(rawType, superAccess = False, tree.srcPos))
        else if name.toTermName == nme.ERROR: setType(UnspecifiedErrorType)
        else: errorTree(tree, MissingIdent(tree, kind, name, pt))
    end typedIdent

    override open def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree =
        """ Magic has no `abstract override` modifier. Instead, a member of a trait
            that calls an abstract member it overrides via `super` is `abstract override`.
        """
        tree1 = super.typedSelect(tree, pt)
        match tree1:
        case Select(Super(_, mix), _) if mix.name.isEmpty and tree1.symbol.`is`(Deferred):
            cls = ctx.owner.enclosingClass
            if cls.`is`(Trait):
                member = tree1.symbol.overridingSymbol(cls.asClass)
                if member.exists and member.`is`(Method): member.setFlag(AbsOverride)
        case _: ()
        tree1

    override open def typedApply(tree: untpd.Apply, pt: Type)(using Context): Tree =
        """ An application `local(e)` of `magic.local` is typed as `e`. Typing it as a call
            of the generic method would lose type information: in `xs.map(local(x => f(x)))`,
            the element type of the result would be inferred as `Any`, since the result type
            of the lambda does not propagate through the type parameter of `local`.
        """
        match tree:
        case Apply(untpd.Ident(nme.local) as fn, arg :: Nil) if not arg.isInstanceOf[untpd.NamedArg]:
            fn1 = typedUnadapted(fn, WildcardType)
            if fn1.symbol == defn.Magic_local: typed(arg, pt)
            else: super.typedApply(cpy.Apply(tree)(untpd.TypedSplice(fn1), arg :: Nil), pt)
        case _:
            match untpd.methPart(tree.fun):
            case Select(_, nme.CONSTRUCTOR):
                addMissingEmptyClause(super.typedApply(mapNew(tree, pt, asParent = False).asInstanceOf[Apply], pt))
            case _: super.typedApply(tree, pt)

    private def addMissingEmptyClause(app: Tree)(using Context): Tree =
        """ If `app` is an apply method call converted from a `new` expression,
            add a missing () clause if the created class has only using parameters.
        """
        def onlyUsingApps(app: Tree): Boolean =
            match app:
            case Apply(fn, _) as app: app.applyKind == ApplyKind.Using and onlyUsingApps(fn)
            case _: True

        match app.tpe.widen:
        case MethodType(Nil) if app.symbol.name == nme.apply and onlyUsingApps(app): app.appliedToNone
        case _: app

    private def checkEligibleForNew(tp: Type, asParent: Boolean, pos: SrcPos)(using Context): Type =
        def fail(msg: Message) = errorType(msg, pos)
        if not tp.isValueType or not isFullyDefined(tp, ForceDegree.flipBottom) or not isSkolemFree(tp):
            fail(em"no expected type for new; a type has to be given explicitly")
        else:
            cref = tp.underlyingClassRef(refinementOK = asParent)
            csym = cref.typeSymbol
            if not csym.isClass: fail(em"{tp} is not a class type; cannot be instantiated")
            else if csym.isPrimitiveValueClass or cref.isTopType and not cref.isAnyRef:
                fail(em"{csym} cannot be instantiated")
            else if asParent and csym.`is`(Final):
                fail(em"{csym} is final; cannot create an anonymous subclass")
            else if not asParent and csym.isOneOf(AbstractOrTrait):
                fail(em"{csym} is abstract; cannot be instantiated")
            else: tp

    private def inferredForEmpty(pt: Type, asParent: Boolean, hasArgs: Boolean, pos: SrcPos)(using Context): untpd.Tree =
        def reduce(tp: Type): Type =
            match tp:
            case OrNull(tp1): reduce(tp1)
            case AppliedType(tycon, args) if hasArgs and args.exists(arg => arg.isInstanceOf[TypeBounds] or not isFullyDefined(arg, ForceDegree.none)):
                tycon
            case _: tp

        inferredType = checkEligibleForNew(reduce(pt), asParent, pos)
        untpd.TypedSplice(TypeTree(inferredType).withSpan(pos.span))

    private def mapNew(tree: untpd.Tree, pt: Type, asParent: Boolean)(using Context): untpd.Tree =
        """ Map a class instance creation expression new ...
             - If the class is missing infer it from the expected type `pt`.
             - If the class is defined in Magic, and we are not in an extends clause,
               map it to a call of an apply method in the companion object of the class.
               Excluded: Module classes, anonymous classes, and enum cases (because
               enum's apply method widens the type, so `new Case()` has a more precise
               type than `Case()`).
        """
        match tree:
        case New(EmptyTree): cpy.New(tree)(inferredForEmpty(pt, asParent, hasArgs = True, tree.srcPos))
        case Apply(fn, args) as tree: cpy.Apply(tree)(mapNew(fn, pt, asParent), args)
        case Select(qual, nme.CONSTRUCTOR) as tree:
            qual1 = mapNew(qual, pt, asParent)
            match qual1:
            case New(tpt) if not asParent and not ctx.owner.isPrimaryConstructor and not ctx.isAfterTyper and not ctx.mode.`is`(Mode.InAnnotation):
                # convert to apply method call if it's a Magic constructor and we are outside its
                # class or companion
                tpt1 = typedAheadType(tpt)
                if tpt1.tpe.classSymbol.`is`(Magic, butNot = Module):
                    #println(i"typed ahead: $tpt1: ${tpt1.tpe} ${tpt1.tpe.toString} in ${ctx.owner}")
                    eligible = checkEligibleForNew(tpt1.tpe.etaCollapse, asParent = False, tree.srcPos)
                    clsRef = eligible.underlyingClassRef(refinementOK = False)
                    typeArgs = eligible.dealias.argInfos
                    match clsRef:
                    case (clsRef: TypeRef) if clsRef.symbol.`is`(Magic, butNot = Module) and not clsRef.symbol.isAnonymousClass and not clsRef.typeSymbol.isEnumCase:
                        cls = clsRef.symbol
                        modul = cls.companionModule
                        if not ctx.owner.isContainedIn(modul.moduleClass) and not ctx.owner.isContainedIn(cls):
                            companionRef = TermRef(clsRef.prefix, modul)
                            try:
                                constrRef = untpd.Select(untpd.ref(companionRef).withSpan(tree.span), nme.apply)
                                return:
                                    (if typeArgs.isEmpty: constrRef else: untpd.TypeApply(constrRef, typeArgs.map(untpd.TypeTree)))
                                #.showing(i"xpand $tree --> $result")
                            except TypeError as ex:
                                report.error(em"No constructor method found for {clsRef}:\n{ex.getMessage}", tree.srcPos)
                    case _: ()
            case _: ()
            cpy.Select(tree)(qual1, tree.name)
        case _: tree

    override open def typedNew(tree: untpd.New, pt: Type)(using Context): Tree =
        match tree.tpt:
        case (impl: untpd.Template):
            parents1 =
                if impl.parents.isEmpty: inferredForEmpty(pt, asParent = True, hasArgs = False, tree.srcPos) :: Nil
                else: impl.parents.mapConserve(mapNew(_, pt, asParent = True))

            impl1 = cpy.Template(impl)(parents = parents1)
            super.typedNew(cpy.New(tree)(impl1), pt)
        case _: super.typedNew(tree, pt)

    override protected def infixOperandIsSingle(using Context): Boolean = True
    """ In Magic, `l op (a, b)` always passes the tuple `(a, b)` as a single argument"""

    override def typedInfixOp(tree: untpd.InfixOp, pt: Type)(using Context): Tree =
        match MagicDesugar.infixOp(tree):
        case (tree1: untpd.InfixOp): super.typedInfixOp(tree1, pt)
        case tree1: typedUnadapted(tree1, pt)

    override open def typedCase(tree: untpd.CaseDef, sel: Tree, wideSelType: Type, pt: Type)(using Context): CaseDef =
        originalCtx = ctx
        val gadtCtx: Context = ctx.fresh.setFreshGADTBounds
        pat1 = typedPattern(tree.pat, wideSelType)(using gadtCtx)
        var rhsCtx := Nullables.caseContext(sel, pat1)(using gadtCtx.fresh.setNewScope)
        if sel.isEmpty and wideSelType.isRef(defn.ThrowableClass):
            # it's a handler of an Except clause.
            rhsCtx := rhsCtx.withProperty(CaughtExeption, Some(pat1.symbol))
        caseRest(tree, pat1, pt, originalCtx)(using rhsCtx)

    override def typedThrow(tree: untpd.Throw)(using Context): Tree =
        """ Map  `raise`                 to `throw exc` where `exc` is the closest
                                                        enclosing handled exception
            Map  `raise exc from cause`  to `throw exc.initCause(cause)`
        """
        match tree.expr:
        case EmptyTree:
            match ctx.property(CaughtExeption):
            case Some(exc):
                throw1 = untpd.Throw(untpd.ref(exc).withSpan(tree.span))
                super.typedThrow(throw1)
            case `None`: errorTree(tree, em"raise outside handler needs an exception argument")
        case Thicket(exc :: cause :: Nil):
            exc1 = untpd.Apply(untpd.Select(exc, nme.initCause), cause :: Nil)
            throw1 = untpd.Throw(exc1).withSpan(tree.span)
            super.typedThrow(throw1)
        case _: super.typedThrow(tree)

    override open def typedRefinedTypeTree(tree: untpd.RefinedTypeTree)(using Context): TypTree =
        val RefinedTypeTree(tpt, refinements) = tree.runtimeChecked
        refineCls = newRefinedClassSymbol(tree.span).asClass

        tpt1 =
            match tpt:
            case Typed(Ident(name) as id, tpt1):
                refineCls.enter(newSelfSym(refineCls, id.name.asTermName))
                tpt2 = typedType(tpt1)
                cpy.Typed(tree)(id.withType(tpt2.tpe), tpt2).withType(tpt2.tpe)
            case _: typedType(tpt)

        def typedRefinement(refine: untpd.Tree)(using Context): Tree =
            refineCls.enter(createSymbol(refine))
            typed(refine)

        refineCtx = ctx.localContext(tree, refineCls)
        val refinements1: List[Tree] = refinements.mapconserve(typedRefinement(_)(using refineCtx))
        assignType(cpy.RefinedTypeTree(tree)(tpt1, refinements1), tpt1, refinements1, refineCls)
    end typedRefinedTypeTree

    override def typedImportQualifier(imp: untpd.Import, typd: (untpd.Tree, Type) => Tree)(using Context): Tree =
        match imp.expr:
        case untpd.EmptyTree: super.typedImportQualifier(imp, typd)
        case _: typd(anchorQualid(imp.expr), AnySelectionProto)

    def anchorQualid(tree: untpd.Tree)(using Context): untpd.Tree =
        """ Map relative imports '.p' to 'p'
            Map absolute imports and package clauses `p` to `_root_.p`.
        """
        match tree:
        case Select(EmptyTree, name): cpy.Ident(tree)(name)
        case Ident(name): cpy.Select(tree)(untpd.ref(defn.RootPackage), name)
        case Select(qual, name): cpy.Select(tree)(anchorQualid(qual), name)
        case _: tree

    override def typedPackageId(tree: untpd.Tree)(using Context): untpd.Tree =
        """ The outermost package clause is anchored at the root. A nested package clause,
            which the parser generates for each further directory of a source's path, is
            relative to its enclosing package.
        """
        anchored = if ctx.owner.isEffectiveRoot: anchorQualid(tree) else: tree
        typedExpr(anchored, AnySelectionProto)

    private def isNumericConversion(conv: Symbol)(using Context): Boolean =
        numericClasses = defn.ScalaExtendedNumericClasses()
        numericClasses.contains(conv.maybeOwner.companionClass)
        and numericClasses.contains(conv.info.finalResultType.classSymbol)

    private def isStdlibConversion(conv: Symbol)(using Context): Boolean =
        """ Is `conv` a conversion defined in the standard library, in package `scala` or one of
            its subpackages? Such conversions are extension methods in an older style, which
            user code can't add to. Deprecated conversions are excluded.
        """
        conv.ownersIterator.contains(defn.ScalaPackageClass) and not conv.hasAnnotation(defn.DeprecatedAnnot)
        and not disabledPredefConversionNames.contains(conv.name)

    override open def checkImplicitConversionUseOK(tree: Tree, expected: Type)(using Context): Boolean =
        """ Don't allow implicit conversions, unless `expected` is an into type, or the
            conversion is a numeric widening or comes from the standard library.
            For a conversion instance, the test looks at the instance, not at its `apply`
            method, since the latter can be inherited from `scala.Conversion`.
        """
        convRef = methPart(tree).tpe
        if isApplicableConversion(convRef, expected): True
        else:
            match convRef:
            case (convRef: TermRef) if not tree.symbol.info.isErroneous:
                report.error(
                    em"Implicit conversion to type {expected} is not to an `into[...]` type.\n                |Therefore, the implicit conversion {conversionOf(convRef).showLocated} cannot be used",
                    tree.srcPos
                )
            case _: ()
            False

    override def typedDesugared(tree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
        typedUnadapted(MagicDesugar(tree, pt), pt, locked)

    override def preprocessDef(tree: untpd.DefTree)(using Context): untpd.Tree =
        match tree:
        case (tree: untpd.TypeDef) if tree.isClassDef:
            cpy.TypeDef(tree)(tree.name, MagicDesugar.preprocessTemplate(tree.rhs.asInstanceOf[Template]))
        case (tree: untpd.ModuleDef):
            cpy.ModuleDef(tree)(tree.name, MagicDesugar.preprocessTemplate(tree.impl))
        case (tree: untpd.PatDef):
            cpy.PatDef(tree)(tree.mods, tree.pats.mapConserve(MagicDesugar.bindAsPatterns), tree.tpt, tree.rhs)
        case _: tree

    override def isClashing(denot: SymDenotation)(using Context): Boolean =
        """ A synthetic magic apply method clashes with an existing concrete method if
            the two types match up to the first term parameter section, or
            the two types have the same erasure.
        """
        def clashWith(alt: SingleDenotation): Boolean =  # full match, rejects denots with same erasure
            alt.symbol != denot.symbol and not alt.symbol.`is`(Deferred)
            and (TypeComparer.matchesType(denot.info, alt.info, relaxed = True, firstOnly = True) or denot.matches(alt))

        def definesMember = denot.owner.info.decls.lookupAll(denot.name).exists(clashWith)

        def inheritsConcreteMember =
            denot.owner.asClass.info.parents.exists(parent => parent.member(denot.name).hasAltWith(clashWith))

        super.isClashing(denot)
        or denot.name == nme.apply and denot.symbol.isMagic and (definesMember or inheritsConcreteMember)
    end isClashing

    override def postProcessInfo(mdef: MemberDef, sym: Symbol)(using Context): MemberDef =
        """ In addition to what Typer does:
             - Given a `inline val x: T = rhs` if `rhs` is and `T` is a matching non-constant type,
               narrow `T` to the type of `rhs`.
        """
        match super.postProcessInfo(mdef, sym):
        case (vdef: ValDef) if vdef.symbol.`is`(Inline) and not vdef.tpt.tpe.isInstanceOf[ConstantType] and vdef.rhs.tpe.isInstanceOf[ConstantType] and vdef.rhs.tpe <:< vdef.tpt.tpe:
            vdef.symbol.info := vdef.rhs.tpe
            tpd.cpy.ValDef(vdef)(tpt = TypeTree(vdef.rhs.tpe).withSpan(vdef.tpt.span))
        case mdef: mdef

    override def typedInterpolated(tree: untpd.InterpolatedString, pt: Type, locked: TypeVars)(using Context) =
        """ A character literal `c'x'` or `c"x"`, which applies the `c` interpolator of
            package `magic` to a string with a single character, is the Char constant `'x'`.
            This holds for expressions as well as patterns.
        """
        if ctx.mode.`is`(Mode.Pattern) and tree.id == defn.Magic_c.name:
            # Type the pattern as an expression, and keep the result if it is a character
            # literal. Otherwise, type it as an extractor pattern.
            exprCtx = ctx.fresh.setNewTyperState().retractMode(Mode.Pattern)
            expr = typedCharLiteral(tree, pt, locked)(using exprCtx)
            if expr.isInstanceOf[Literal] or expr.symbol == defn.Magic_c:
                exprCtx.typerState.commit()
                expr
            else: super.typedInterpolated(tree, pt, locked)
        else: typedCharLiteral(tree, pt, locked)

    private def typedCharLiteral(tree: untpd.InterpolatedString, pt: Type, locked: TypeVars)(using Context): Tree =
        match super.typedInterpolated(tree, pt, locked):
        case (app: Apply) if app.symbol == defn.Magic_c:
            match tree.segments:
            case untpd.Literal(Constant(s: String)) :: Nil:
                if s.length == 1: Literal(Constant(s(0))).withSpan(tree.span)
                else:
                    found =
                        if s.codePointCount(0, s.length) == 1: "a code point that needs two 16-bit characters was found"
                        else: s"{s.length} characters were found"

                    report.error(em"character literal must consist of a single character, but {found}", tree.srcPos)
                    app
            case _:
                report.error(
                    em"'c' interpolator for characters must be followed by a one-character string literal",
                    tree.srcPos
                )
                app
        case tree1: tree1

    private def adaptStringToChar(tree: Tree, pt: Type)(using Context): Tree =
        match tree:
        case Literal(Constant(str: String)) if pt.derivesFrom(defn.CharClass) and str.length == 1:
            tpd.cpy.Literal(tree)(Constant(str(0)))
        case _: tree

    override open def healAdapt(tree: Tree, pt: Type)(using Context): Tree =
        """ Convert string character string literals to characters if required by
            expected type.
        """
        adaptStringToChar(tree, pt)

    override protected open def checkEqualityEvidence(tree: Tree, pt: Type)(using Context): Tree =
        """ Convert string character string literals to characters if required by
            expected type. Otherwise check equality evidence as usual.
        """
        adapted = adaptStringToChar(tree, pt)
        if adapted is tree: super.checkEqualityEvidence(tree, pt) else: adapted
