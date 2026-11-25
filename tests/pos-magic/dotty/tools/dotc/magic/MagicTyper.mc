# package dotty.tools
# package dotc
# package magic
from core import *
from ast import *
from Trees import *
from Constants import *
from StdNames import *
from Scopes import *
from Denotations import *
from Contexts import *
from Symbols import *
from Types import *
from SymDenotations import *
from Annotations import *
from Names import *
from NameOps import *
from NameKinds import *
from NamerOps import *
from ContextOps import *
from Flags import *
from typer import *
from ProtoTypes import *
from Decorators import *
from annotation import constructorOnly
from util.Stats import *
from config.Printers import typr
from typer import *
from reporting import *
from ErrorReporting import *
from scala.collection import mutable
from util import SrcPos
from annotation import tailrec
from backend.sjs import JSDefinitions
from util import Property

object MagicTyper:
    private val CaughtExeption: Property.Key[Symbol] = Property.Key()
    """ The closest enclosing caught exception binder"""

    private val disabledPredefConversionNames: Set[Name] =
        Set("tuple2ToZippedOps".toTermName, "tuple3ToZippedOps".toTermName)

class MagicTyper(nestingLevel: Int = 0) extends Typer(nestingLevel):
    from MagicTyper import *
    from Typer import *
    from tpd import cpy as _, *
    from untpd import cpy
    override def newLikeThis(nestingLevel: Int): Typer = MagicTyper(nestingLevel)
    override val desugar: MagicDesugar = MagicDesugar

    private var unimported: Set[Symbol] := Set.empty
    """ A temporary data item valid for a single `findRef`:
        The set of all root import symbols that have been
        encountered as a qualifier of an import so far.
        Note: It would be more proper to move importedFromRoot into typedIdent.
        We should check that this has no performance degradation, however.
    """

    private def resolve(name: Name, required: FlagSet, excluded: FlagSet, pos: SrcPos, extMethod: Boolean = False, relImport: Boolean = False)(using Context): Type =
        """ Find the type of an identifier with given `name` in given context `ctx`.
             @param name       the name of the identifier
             @param required   flags the result's symbol must have
             @param excluded   flags the result's symbol must not have
             @param pos        indicates position to use for error reporting
             @param extMethod  true if `resolve` is called from an expansion of
                               an extension method, i.e. when `e.m` is expanded to `m(e)` and
                               a reference for `m` is searched.
             @param relImport  true if we resolve a relative import. In that case, we also
                               consider modules in enclosing packages.
        """
        from BindingPrec import *
        refctx = ctx
        def fail(msg: Message) = report.error(msg, pos)

        def qualifies(denot: Denotation): Boolean =
            """ A symbol qualifies if it really exists and is not a package class.
                Package classes are part of their parent's scope, because otherwise
                we could not reload them via `_.member`. On the other hand, accessing a
                package as a type from source is always an error.
            """
            reallyExists(denot) and not denot.symbol.`is`(PackageClass)

        def resolveRecur(previous: Type, prevPrec: BindingPrec, prevCtx: Context)(using Context): Type =
            """ Find the denotation of enclosing `name` in given context `ctx`.
                @param previous    A denotation that was found in a more deeply nested scope,
                                   or else `NoDenotation` if nothing was found yet.
                @param prevPrec    The binding precedence of the previous denotation,
                                   or else `NothingBound` if nothing was found yet.
                @param prevCtx     The context of the previous denotation,
                                   or else `NoContext` if nothing was found yet.
            """
            #println(i"resolve $name $previous ${ctx.owner}, ${ctx.scope}")

            # Can this scope contain new definitions relative to lastCtx, the context
            #/ immediately nested in it? This is usually he first context where either
            # the scope or the owner changes. But for package contexts, it's
            # the opposite: the last context before the package changes. This distinction
            # is made so that top-level imports following a package clause are
            # logically nested in that package clause.
            def isNewDefScopeEnclosing(lastCtx: Context)(using Context) =
                if ctx.owner.`is`(Package) and not ctx.owner.isRoot: ctx.owner `ne` ctx.outer.owner
                else: (ctx.scope `ne` lastCtx.scope) or (ctx.owner `ne` lastCtx.owner)

            def foundRef(found: Type, foundPrec: BindingPrec)(using Context): Type =
                """ Disambiguate previously found result from an inner context
                    with new result found in an outer context and call resolveRecur
                    with winning result and its precedence.
                    @param found     The newly found result
                    @param foundPrec   Its precedence
                """
                #println(i"found: $name, $found, $foundPrec")
                outer = ctx.outer
                if prevPrec.isExplicit and not foundPrec.isExplicit:
                    resolveRecur(previous, prevPrec, prevCtx)(using outer)
                else if prevPrec == NothingBound or not isNewDefScopeEnclosing(prevCtx) and foundPrec.isExplicit and not prevPrec.isExplicit:
                    resolveRecur(found, foundPrec, ctx)(using outer)
                else if TypeComparer.isSameRef(previous, found):
                    resolveRecur(previous, prevPrec, prevCtx)(using outer)
                else if extMethod and foundPrec.isImportPrec and foundPrec == prevPrec:
                    resolveRecur(OrType(previous, found, soft = False), foundPrec, ctx)(using outer)
                else:
                    fail:
                        AmbiguousReference(
                            name,
                            foundPrec,
                            prevPrec,
                            prevCtx,
                            isExtension = previous.termSymbol.`is`(ExtensionMethod) and found.termSymbol.`is`(ExtensionMethod)
                        )
                    resolveRecur(previous, prevPrec, prevCtx)(using outer)

            def selection(imp: ImportInfo, name: Name): Type =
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
                                fail(em"reference to `{name}` is ambiguous; it is imported twice")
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

            # Does reference `tp` refer only to inherited symbols?
            def isInherited(denot: Denotation, curOwner: Symbol) =
                def isCurrent(mbr: SingleDenotation): Boolean =
                    not mbr.symbol.exists or mbr.symbol.owner == curOwner

                curOwner.isClass and denot.matchWith:
                    case (denot: SingleDenotation): not isCurrent(denot)
                    case denot: not denot.hasAltWith(isCurrent)

            def foundDenot(defDenot: Denotation, curOwner: Symbol) =
                found =
                    if isSelfDenot(defDenot):
                        if defDenot.symbol.maybeOwner.exists: curOwner.enclosingClass.thisType
                        else: defDenot.info.asInstanceOf[RecThis]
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
                    case (found: NamedType) if isInherited(found.denot, curOwner): Inheritance
                    case _: Definition

                foundRef(found, foundPrec)

            @tailrec def loop(lastCtx: Context)(using Context): Type =
                curOwner = ctx.owner
                outer = ctx.outer
                if ctx.scope `eq` EmptyScope: return previous
                if isNewDefScopeEnclosing(lastCtx):
                    if prevPrec == Definition or prevPrec == NamedImport and (not extMethod or curOwner.`is`(Package)):
                        return previous
                    else:
                        defDenot = ctx.denotNamed(name, required, excluded)
                        if qualifies(defDenot): return foundDenot(defDenot, curOwner)
                curImport = ctx.importInfo
                if curImport != None and (curImport `ne` outer.importInfo):
                    namedImp = namedImportRef(curImport)
                    if namedImp.exists: foundRef(namedImp, NamedImport)
                    else:
                        wildImp = wildImportRef(curImport)
                        if wildImp.exists: if curImport.isRootImport: wildImp else: foundRef(wildImp, WildImport)  # for root imports, first result always wins
                        else:
                            if curImport.unimported.exists: unimported += curImport.unimported
                            loop(ctx)(using outer)
                else: loop(ctx)(using outer)
            end loop

            loop(NoContext)
        end resolveRecur

        savedUnimported = unimported
        unimported := Set.empty
        try: resolveRecur(NoType, NothingBound, NoContext)
        finally: unimported := savedUnimported
    end resolve

    override def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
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

    override def typedInfixOp(tree: untpd.InfixOp, pt: Type)(using Context): Tree =
        match desugar.infixOp(tree):
        case (tree1: untpd.InfixOp): super.typedInfixOp(tree1, pt)
        case tree1: typedUnadapted(tree1, pt)

    def anchorQualid(tree: untpd.Tree)(using Context): untpd.Tree =
        """ Map relative imports '.p' to 'p'
            Map absolute imports and package clauses `p` to `_root_.p`.
        """
        match tree:
        case Select(EmptyTree, name): cpy.Ident(tree)(name)
        case Ident(name): cpy.Select(tree)(untpd.ref(defn.RootPackage), name)
        case Select(qual, name): cpy.Select(tree)(anchorQualid(qual), name)
        case _: tree

    override def typedCase(tree: untpd.CaseDef, sel: Tree, wideSelType: Type, pt: Type)(using Context): CaseDef =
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

    override def typedImportQualifier(imp: untpd.Import, typd: (untpd.Tree, Type) => Tree)(using Context): Tree =
        match imp.expr:
        case untpd.EmptyTree: super.typedImportQualifier(imp, typd)
        case _: typd(anchorQualid(imp.expr), AnySelectionProto)

    override def typedRefinedTypeTree(tree: untpd.RefinedTypeTree)(using Context): TypTree =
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

    override def typedPackageId(tree: untpd.Tree)(using Context): untpd.Tree =
        typedExpr(anchorQualid(tree), AnySelectionProto)

    private def isNumericConversion(conv: Symbol)(using Context): Boolean =
        numericClasses = defn.ScalaExtendedNumericClasses()
        numericClasses.contains(conv.maybeOwner.companionClass)
        and numericClasses.contains(conv.info.finalResultType.classSymbol)

    private def isPredefConversion(conv: Symbol)(using Context): Boolean =
        conv.maybeOwner == defn.ScalaPredefModuleClass and not conv.hasAnnotation(defn.DeprecatedAnnot)
        and not disabledPredefConversionNames.contains(conv.name)

    override def checkImplicitConversionUseOK(tree: Tree, expected: Type)(using Context): Boolean =
        """ Don't allow implicit conversions, unless `expected` is an into type."""
        sym = tree.symbol
        if expected.isConversionTargetType: True
        else if isNumericConversion(sym) or isPredefConversion(sym): True
        else:
            def conv =
                if sym.`is`(Implicit): sym
                else:
                    match methPart(tree):
                    case Select(qual, _): qual.symbol.orElse(sym.owner)
                    case _: sym.owner

            if not sym.info.isErroneous:
                report.error(
                    em"Implicit conversion to type {expected} is not to an `into[...]` type.\n              |Therefore, the implicit conversion {conv.showLocated} cannot be used",
                    tree.srcPos
                )
            False
#[override
def typedDesugared(tree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree = tree match
  case tree: untpd.CollectionLiteral =>
    typedCollectionLiteral(tree, pt)
  case _ =>
    super.typedDesugared(tree, pt, locked)
]#
