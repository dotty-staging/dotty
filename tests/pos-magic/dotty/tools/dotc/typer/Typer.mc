# package dotty.tools
# package dotc
# package typer
from .backend.sjs import JSDefinitions
from .core import *
from .core.GadtConstraint import GadtState
from .core.TypeErrors import CyclicReference, TypeError
from .ast import *
from .ast.Desugar import desugar
from .Trees import *
from .Constants import *
from .StdNames import *
from .Scopes import *
from .Denotations import *
from .ProtoTypes import *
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
from .Decorators import *
from .ErrorReporting import *
from .Checking import *
from .Inferencing import *
from .Dynamic import isDynamicExpansion
from .EtaExpansion import etaExpand
from .TypeComparer import CompareResult
from .inlines import Inlines, PrepareInlineable
from .util.Spans import *
from .util.chaining import *
from .util.common import *
from .util import Property, SimpleIdentityMap, SrcPos
from .Applications import defaultArgument, wrapDefs
from .collection import mutable
from .Implicits import *
from .util.Stats import record
from .config.Printers import gadts, typr
from .config import Feature
from .Feature import migrateTo3, modularity, sourceVersion, warnOnMigration
from .config.SourceVersion import *
from .rewrites import Rewrites
from .Rewrites import patch
from .staging import StagingLevel
from .reporting import *
from .reporting.messages import AmbiguousExtensionMethod, AmbiguousOverload, AmbiguousReference, AnonymousFunctionMissingParamType, CannotHaveSameNameAs, CannotInstantiateQuotedTypeVar, ClosureCannotHaveInternalParameterDependencies, ConstrProxyShadows, DeprecatedAssignmentSyntax, DuplicateBind, IllegalVariableInPatternAlternative, InlineGivenShouldNotBeFunction, LossyWideningConstantConversion, MatchTypeScrutineeCannotBeHigherKinded, MethodDoesNotTakeParameters, MissingEmptyArgumentList, MissingIdent, MissingReturnTypeWithReturnStatement, NoMatchingOverload, NoReturnFromInlineable, OverloadInRefinement, PackageNameAlreadyDefined, PolymorphicMethodMissingTypeInParent, PureExpressionInStatementPosition, PureUnitExpression, ReassignmentToVal, ReturnOutsideMethodDefinition, StableIdentPattern, SuperCallsNotAllowedInlineable, SymbolIsNotAValue, TypeDoesNotTakeParameters, UnnecessaryNN, ValueDiscarding, WildcardOnTypeArgumentNotAllowedOnNew, WrongNumberOfParameters
from .Nullables import *
from .NullOpsDecorator import *
from .cc import Setup, CheckCaptures
from .cc.CaptureOps import isRetainsLike, derivesFromCapSet, adaptCapSet
from .config import MigrationVersion
from .dotty.tools.dotc.core.Mode import Interactive
from .transform.CheckUnused import withOriginalName
from .dotty.tools.dotc.printing.Formatting import hl
from scala.annotation import unchecked as _, *
from .dotty.tools.dotc.util.chaining import *

object Typer:
    enum BindingPrec:
        """ The precedence of bindings which determines which of several bindings will be
            accessed by an Ident.
        """
        case NothingBound, PackageClause, WildImport, NamedImport, Inheritance, Definition
        def isImportPrec = self == NamedImport or self == WildImport

        def beats(prevPrec: BindingPrec): Boolean =
            """ special cases: definitions beat imports, and named imports beat
                wildcard imports, provided both are in contexts with same scope
            """
            self == Definition or self == NamedImport and prevPrec == WildImport

    def assertPositioned(tree: untpd.Tree)(using Context): Unit =
        """ Assert tree has a position, unless it is empty or a typed splice, or we are in interactive mode where some positions are missing"""
        if not tree.isEmpty and not tree.isInstanceOf[untpd.TypedSplice] and ctx.typerState.isGlobalCommittable and not ctx.mode.`is`(Interactive):
            assert(
                tree.span.exists,
                i"position not set for {tree} # {tree.uniqueId} of {tree.getClass} in {tree.source}"
            )

    val InferredGadtConstraints = new Property.StickyKey[core.GadtConstraint]
    """ An attachment for GADT constraints that were inferred for a pattern."""

    val RefinementFromParent = new Property.StickyKey[Unit]
    """ Indicates that a definition was copied over from the parent refinements"""

    val AscribedToUnit = new Property.StickyKey[Unit]
    """ Indicates that an expression is explicitly ascribed to [[Unit]] type."""

    val AdaptedTree = new Property.StickyKey[tpd.Tree]
    """ Tree adaptation lost fidelity; this attachment preserves the original tree."""

    private val InsertedApply = new Property.Key[Unit]
    """ An attachment on a Select node with an `apply` field indicating that the `apply`
        was inserted by the Typer.
    """

    private val InsertedImplicitOnQualifier = new Property.Key[Unit]
    """ An attachment on a result of an implicit conversion or extension method
        that was added by tryInsertImplicitOnQualifier. Needed to prevent infinite
        expansions in error cases (e.g. in fuzzy/i9293.scala).
    """

    private val DroppedEmptyArgs = new Property.Key[Unit]
    """ An attachment on a tree `t` occurring as part of a `t()` where
        the `()` was dropped by the Typer.
    """

    private[typer] val HiddenSearchFailure = new Property.Key[List[SearchFailure]]
    """ An attachment that indicates a failed conversion or extension method
        search was tried on a tree. This will in some cases be reported in error messages
    """

    private[typer] val InsertedTyped = new Property.Key[Unit]
    """ An attachment on a Typed node. Indicates that the Typed node was synthetically
        inserted by the Typer phase. We might want to remove it for the purpose of inlining,
        but only if it was not manually inserted by the user.
    """

    private[typer] def isSyntheticApply(tree: tpd.Tree, onlyLast: Boolean)(using Context): Boolean =
        """ Is tree a compiler-generated `.apply` node that refers to the apply of a function class?
            @param onlyLast  If true, a synthetic application qualifies only if it cannot
                             immediately be followed by another one.
        """
        match tree:
        case (_: (tpd.Select | tpd.Apply)): tree.hasAttachment(InsertedApply)
        case TypeApply(fn, targs):
            isSyntheticApply(fn, onlyLast) and targs.forall(_.isInstanceOf[tpd.InferredTypeTree])
            and not (onlyLast and defn.isFunctionType(tree.tpe.widen))
        # `f.apply[T]` for a polymorphic function `f: [T] => R` where `R` is a function type
        # is a function value on which another `apply` can be inserted.
        case _: False

    private val alwaysWildcardType: Any => {WildcardType} = Function.const(WildcardType)
    """ Hoisted out for performance"""

    def rememberSearchFailure(tree: tpd.Tree, fail: SearchFailure) =
        """ Add `fail` to the list of search failures attached to `tree`"""
        tree.putAttachment(HiddenSearchFailure, fail :: tree.attachmentOrElse(HiddenSearchFailure, Nil))

    def tryEither[T](op: Context ?=> T)(fallBack: (T, TyperState) => T)(using Context): T =
        nestedCtx = ctx.fresh.setNewTyperState()
        result = op(using nestedCtx)
        if (nestedCtx.reporter.hasErrors and not nestedCtx.reporter.hasStickyErrors):
            record("tryEither.fallBack")
            fallBack(result, nestedCtx.typerState)
        else:
            record("tryEither.commit")
            nestedCtx.typerState.commit()
            result

    def tryAlternatively[T](op1: Context ?=> T)(op2: Context ?=> T)(using Context): T =
        """ Try `op1`, if there are errors, try `op2`, if `op2` also causes errors, fall back
            to errors and result of `op1`.
        """
        tryEither(op1): (failedVal, failedState) =>
            tryEither(op2): (_, _) =>
                failedState.commit()
                failedVal

open class Typer(@constructorOnly nestingLevel: Int = 0) extends Namer, TypeAssigner, Applications, Implicits, ImportSuggestions, Inferencing, Dynamic, Checking, QuotesAndSplices, Deriving, Migrations, SpecStrings:
    """ Typecheck trees, the main entry point is `typed`.

        @param nestingLevel The nesting level of the `scope` of this Typer.
    """
    from .Typer import *
    from .tpd import cpy as _, *
    from .untpd import cpy

    open val scope: MutableScope = newScope(nestingLevel)
    """ The scope of the typer.
        For nested typers (cf `Namer#nestedTyper`), this is a place parameters are
        entered during completion and where they survive until typechecking. A
        context with this typer also has this scope.
    """

    private var unimported: Set[Symbol] := Set.empty
    """ A temporary data item valid for a single `findRef`:
        The set of all root import symbols that have been
        encountered as a qualifier of an import so far.
        Note: It would be more proper to move importedFromRoot into typedIdent.
        We should check that this has no performance degradation, however.
    """

    private var foundUnderScala2: Type := NoType
    """ Temporary data item for single call to typed ident:
        This symbol would be found under Scala2 mode, but is not
        in dotty (because dotty conforms to spec section 2
        wrt to package member resolution but scalac doe not).
    """

    # Overridden in derived typers
    open def newLikeThis(nestingLevel: Int): Typer = new Typer(nestingLevel)

    #[protected]# open def migrate[T](migration: => T, disabled: => T = ()): T = migration
    """ Apply given migration. Overridden to use `disabled` instead in ReTypers."""

    open def findRef(name: Name, pt: Type, required: FlagSet, excluded: FlagSet, pos: SrcPos, altImports: mutable.ListBuffer[TermRef] | Null = None)(using Context): Type =
        """ Find the type of an identifier with given `name` in given context `ctx`.
             @param name       the name of the identifier
             @param pt         the expected type
             @param required   flags the result's symbol must have
             @param excluded   flags the result's symbol must not have
             @param pos        indicates position to use for error reporting
             @param altImports a ListBuffer in which alternative imported references are
                               collected in case `findRef` is called from an expansion of
                               an extension method, i.e. when `e.m` is expanded to `m(e)` and
                               a reference for `m` is searched. `null` in all other situations.
        """
        refctx = ctx
        noImports = ctx.mode.`is`(Mode.InPackageClauseName)
        def suppressErrors = excluded.`is`(PhantomSymbol)
        # when searching for references shadowed by a constructor proxy, do not report errors
        def fail(msg: Message) = if not suppressErrors: report.error(msg, pos)

        def qualifies(denot: Denotation): Boolean =
            """ A symbol qualifies if it really exists and is not a package class.
                Package classes are part of their parent's scope, because otherwise
                we could not reload them via `_.member`. On the other hand, accessing a
                package as a type from source is always an error.

                In addition:
                  - if we are in a constructor of a pattern, we ignore all definitions
                    which are parameterized (including nullary) methods and not accessors
                    (note: if we don't do that case x :: xs in class List would return the :: method).
                  - Members of the empty package can be accessed only from within the empty package.
                    Note: it would be cleaner to never nest package definitions in empty package definitions,
                    but then we'd have to give up the fiction that a compilation unit consists of
                    a single tree (because a source file may have both toplevel classes which go
                    into the empty package and package definitions, which would have to stay outside).
                    Since the principle of a single tree per compilation unit is assumed by many
                    tools, we did not want to take that step.
            """
            def isRealMethod(sd: SingleDenotation): Boolean =
                sd.symbol.`is`(Method, butNot = Accessor) and not sd.info.isParameterless

            reallyExists(denot) and (not pt.isInstanceOf[UnapplySelectionProto] or denot.hasAltWith(not isRealMethod(_))) and not denot.symbol.`is`(PackageClass) and:
                var owner := denot.symbol.maybeOwner
                if owner.isPackageObject: owner := owner.owner
                not owner.isEmptyPackage or ctx.owner.enclosingPackageClass.isEmptyPackage

        def findRefRecur(previous: Type, prevPrec: BindingPrec, prevCtx: Context)(using Context): Type =
            """ Find the denotation of enclosing `name` in given context `ctx`.
                @param previous    A denotation that was found in a more deeply nested scope,
                                   or else `NoDenotation` if nothing was found yet.
                @param prevPrec    The binding precedence of the previous denotation,
                                   or else `nothingBound` if nothing was found yet.
                @param prevCtx     The context of the previous denotation,
                                   or else `NoContext` if nothing was found yet.
            """
            from .BindingPrec import *

            def checkNewOrShadowed(found: Type, newPrec: BindingPrec, scala2pkg: Boolean = False)(using Context): Type =
                """ Check that any previously found result from an inner context
                    does properly shadow the new one from an outer context.
                    @param found     The newly found result
                    @param newPrec   Its precedence
                    @param scala2pkg Special mode where we check members of the same package, but defined
                                     in different compilation units under Scala2. If set, and the
                                     previous and new contexts do not have the same scope, we select
                                     the previous (inner) definition. This models what scalac does.
                """
                if not previous.exists or TypeComparer.isSameRef(previous, found): found
                else if (prevCtx.scope `eq` ctx.scope) and newPrec.beats(prevPrec):
                    # special cases: definitions beat imports, and named imports beat
                    # wildcard imports, provided both are in contexts with same scope
                    found
                else if:
                    newPrec == WildImport and ctx.outersIterator.exists: ctx =>
                        importInfo = ctx.importInfoIfImportContext
                        (importInfo `ne` None) and namedImportRef(importInfo).exists
                :
                    # Don't let two ambiguous wildcard imports rule over
                    # a winning named import. See pos/i18529.
                    found
                else:
                    if not scala2pkg and not previous.isError and not found.isError:
                        fail:
                            AmbiguousReference(
                                name,
                                newPrec,
                                prevPrec,
                                prevCtx,
                                isExtension = previous.termSymbol.`is`(ExtensionMethod) and found.termSymbol.`is`(ExtensionMethod)
                            )
                    previous

            def checkImportAlternatives(previous: Type, prevPrec: BindingPrec, prevCtx: Context)(using Context): Type =
                """ Assemble and check alternatives to an imported reference. This implies:
                     - If we expand an extension method (i.e. altImports != null),
                       search imports on the same level for other possible resolutions of `name`.
                       The result and altImports together then contain all possible imported
                       references of the highest possible precedence, where `NamedImport` beats
                       `WildImport`.
                     - Find a posssibly shadowing reference in an outer context.
                       If the result is the same as `previous`, check that it is new or
                       shadowed. This order of checking is necessary since an outer package-level
                       definition might trump two conflicting inner imports, so no error should be
                       issued in that case. See i7876.scala.
                    @param previous   the previously found reference (which is an import)
                    @param prevPrec   the precedence of the reference (either NamedImport or WildImport)
                    @param prevCtx    the context in which the reference was found
                    @param using_Context the outer context of `precCtx`
                """
                curImport = ctx.importInfoIfImportContext
                if altImports != None and curImport != None:
                    def addAltImport(altImp: TermRef) =
                        if not TypeComparer.isSameRef(previous, altImp) and not altImports.exists(TypeComparer.isSameRef(_, altImp)):
                            altImports += altImp

                    match namedImportRef(curImport):
                    case (altImp: TermRef):
                        if prevPrec == WildImport:
                            # Discard all previously found references and continue with `altImp`
                            altImports.clear()
                            checkImportAlternatives(altImp, NamedImport, ctx)(using ctx.outer)
                        else:
                            addAltImport(altImp)
                            checkImportAlternatives(previous, prevPrec, prevCtx)(using ctx.outer)
                    case _:
                        if prevPrec == WildImport:
                            match wildImportRef(curImport):
                            case (altImp: TermRef): addAltImport(altImp)
                            case _: ()
                        checkImportAlternatives(previous, prevPrec, prevCtx)(using ctx.outer)
                else:
                    found = findRefRecur(previous, prevPrec, prevCtx)
                    if found `eq` previous: checkNewOrShadowed(found, prevPrec)(using prevCtx) else: found
            end checkImportAlternatives

            def selection(imp: ImportInfo, name: Name, checkBounds: Boolean): Type =
                match imp.importSym.info:
                case ImportType(expr):
                    pre = expr.tpe

                    def findMember(excluded: FlagSet) =
                        if ctx.isJava: ctx.javaFindMember(name, pre, lookInCompanion = True, required, excluded)
                        else: pre.memberBasedOnFlags(name, required, excluded)

                    denot0 = findMember(excluded)
                    var accessibleDenot := denot0.accessibleFrom(pre)(using refctx)
                    if not accessibleDenot.exists and denot0.hasAltWith(_.symbol.`is`(Private)):
                        # Tricky case where when selecting a member we find a private definition
                        # first, which is not accessible, but which shadows another definition.
                        # In this case, select by not looking at private members at all.
                        accessibleDenot := findMember(excluded | Private).accessibleFrom(pre)(using refctx)
                    # Pass refctx so that any errors are reported in the context of the
                    # reference instead of the context of the import scope
                    if accessibleDenot.exists:
                        denot =
                            if checkBounds:
                                accessibleDenot.filterWithPredicate: mbr =>
                                    mbr.matchesImportBound(if mbr.symbol.`is`(Given): imp.givenBound else: imp.wildcardBound)
                            else: accessibleDenot

                        def isScalaJsPseudoUnion =
                            denot.name == tpnme.raw.BAR and ctx.settings.scalajs.value
                            and denot.symbol == JSDefinitions.jsdefn.PseudoUnionClass

                        # Just like Scala2Unpickler reinterprets Scala.js pseudo-unions
                        # as real union types, we want references to `A | B` in sources
                        # to be typed as a real union even if `js.|` has been imported,
                        # so we ignore that import.
                        if reallyExists(denot) and not isScalaJsPseudoUnion:
                            if unimported.isEmpty or not unimported.contains(pre.termSymbol):
                                return pre.select(name, denot).makePackageObjPrefixExplicit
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

                            checkUnambiguous(selection(imp, memberName, checkBounds = False))
                        else: recur(rest)
                    case nil: NoType

                recur(imp.selectors)

            def wildImportRef(imp: ImportInfo)(using Context): Type =
                """ The type representing a wildcard import with enclosing name when imported
                    from given import info
                """
                if (imp.isWildcardImport and not imp.excluded.contains(name.toTermName) and name != nme.CONSTRUCTOR):
                    selection(imp, name, checkBounds = True)
                else: NoType

            def isSelfDenot(denot: Denotation)(using Context) =
                """ Is `denot` the denotation of a self symbol?"""
                match denot:
                case (denot: SymDenotation): denot.`is`(SelfName)
                case _: False

            def isPossibleImport(prec: BindingPrec)(using Context) =
                """ Would import of kind `prec` be not shadowed by a nested higher-precedence definition?"""
                not noImports
                and (prevPrec.ordinal < prec.ordinal or prevPrec == prec and (prevCtx.scope `eq` ctx.scope))

            @tailrec def loop(lastCtx: Context)(using Context): Type =
                if (ctx.scope `eq` EmptyScope): previous
                else:
                    var result: Type := NoType
                    curOwner = ctx.owner

                    def isTransparentPackageObject =
                        """ Is curOwner a package object that should be skipped?
                            A package object should always be skipped if we look for a term.
                            That way we make sure we consider all overloaded alternatives of
                            a definition, even if they are in different source files.
                            If we are looking for a type, a package object should be skipped
                            only if it does not contain opaque definitions. Package objects
                            with opaque definitions are significant, since opaque aliases
                            are only seen if the prefix is the this-type of the package object.
                        """
                        curOwner.isPackageObject and (name.isTermName or not curOwner.`is`(Opaque))

                    # Can this scope contain new definitions? This is usually the first
                    # context where either the scope or the owner changes wrt the
                    # context immediately nested in it. But for package contexts, it's
                    # the opposite: the last context before the package changes. This distinction
                    # is made so that top-level imports following a package clause are
                    # logically nested in that package clause. Finally, for the root package
                    # we switch back to the original test. This means that top-level packages in
                    # the root package take priority over root imports. For instance,
                    # a top-level io package takes priority over scala.io.
                    # It would be nice if we could drop all this complication, and
                    # always use the second condition. Unfortunately compileStdLib breaks
                    # with an error on CI which I cannot replicate locally (not even
                    # with the exact list of files given).
                    isNewDefScope =
                        if curOwner.`is`(Package) and not curOwner.isRoot: curOwner `ne` ctx.outer.owner
                        else:
                            ((ctx.scope `ne` lastCtx.scope) or (curOwner `ne` lastCtx.owner)) and not isTransparentPackageObject

                    # Does reference `tp` refer only to inherited symbols?
                    def isInherited(denot: Denotation) =
                        def isCurrent(mbr: SingleDenotation): Boolean =
                            not mbr.symbol.exists or mbr.symbol.owner == ctx.owner

                        match denot:
                        case (denot: SingleDenotation): not isCurrent(denot)
                        case denot: not denot.hasAltWith(isCurrent)

                    def checkNoOuterDefs(denot: Denotation, last: Context, prevCtx: Context): Unit =
                        def sameTermOrType(d1: SingleDenotation, d2: Denotation) =
                            d2.containsSym(d1.symbol) or d2.hasUniqueSym and:
                                sym1 = d1.symbol
                                sym2 = d2.symbol
                                if sym1.isTerm: sym1.isStableMember and sym2.isStableMember and sym1.termRef =:= sym2.termRef
                                else: (sym1.isAliasType or sym2.isAliasType) and d1.info =:= d2.info

                        outer = last.outer
                        owner = outer.owner
                        if (owner `eq` last.owner) and (outer.scope `eq` last.scope):
                            checkNoOuterDefs(denot, outer, prevCtx)
                        else if not owner.`is`(Package):
                            scope = if owner.isClass: owner.info.decls else: outer.scope
                            competing = scope.denotsNamed(name).filterWithFlags(required, excluded)
                            if competing.exists:
                                symsMatch = competing.filterWithPredicate(sd => sameTermOrType(sd, denot)).exists
                                if not symsMatch and not suppressErrors:
                                    report.errorOrMigrationWarning(
                                        AmbiguousReference(name, Definition, Inheritance, prevCtx)(using outer),
                                        pos,
                                        MigrationVersion.Scala2to3
                                    )
                                    if MigrationVersion.Scala2to3.needsPatch:
                                        patch(
                                            Span(pos.span.start),
                                            if prevCtx.owner == refctx.owner.enclosingClass: "this." else: s"{prevCtx.owner.name}.this."
                                        )
                            else: checkNoOuterDefs(denot, outer, prevCtx)

                    if isNewDefScope:
                        defDenot = ctx.denotNamed(name, required, excluded)
                        if (qualifies(defDenot)):
                            found =
                                if (isSelfDenot(defDenot)): curOwner.enclosingClass.thisType
                                else if (ctx.isJava and defDenot.symbol.isStatic): defDenot.symbol.namedType
                                else if (ctx.isJava and defDenot.symbol.isClass):
                                    # in a java context a raw identifier to a class should have a widened prefix.
                                    defDenot.symbol.javaTypeRef
                                else:
                                    effectiveOwner =
                                        if (curOwner.isTerm and defDenot.symbol.maybeOwner.isType):
                                            # Don't mix NoPrefix and thisType prefixes, since type comparer
                                            # would not detect types to be compatible.
                                            defDenot.symbol.owner
                                        else: curOwner

                                    effectiveOwner.thisType.select(name, defDenot).makePackageObjPrefixExplicit

                            if not curOwner.`is`(Package) or defDenot.isDefinedInCurrentUnit:
                                result := checkNewOrShadowed(found, Definition)  # no need to go further out, we found highest prec entry
                                match found:
                                case (found: NamedType) if curOwner.isClass and isInherited(found.denot) and not ctx.compilationUnit.isJava:
                                    checkNoOuterDefs(found.denot, ctx, ctx)
                                case _: ()
                            else:
                                if migrateTo3 and not foundUnderScala2.exists:
                                    foundUnderScala2 := checkNewOrShadowed(found, Definition, scala2pkg = True)
                                if (defDenot.symbol.`is`(Package)):
                                    result := checkNewOrShadowed(previous `orElse` found, PackageClause)
                                else if (prevPrec.ordinal < PackageClause.ordinal):
                                    result := findRefRecur(found, PackageClause, ctx)(using ctx.outer)
                    if result.exists: result  # find import
                    else:
                        outer = ctx.outer
                        curImport = ctx.importInfo
                        if (curOwner.`is`(Package) and curImport != None and curImport.isRootImport and previous.exists):  # no more conflicts possible in this case
                            previous
                        else if (isPossibleImport(NamedImport) and curImport != None and (curImport `ne` outer.importInfo)):
                            def updateUnimported() = if (curImport.unimported `ne` NoSymbol): unimported += curImport.unimported
                            namedImp = namedImportRef(curImport)
                            if (namedImp.exists): checkImportAlternatives(namedImp, NamedImport, ctx)(using outer)
                            else if (isPossibleImport(WildImport) and not curImport.importSym.isCompleting):
                                wildImp = wildImportRef(curImport)
                                if (wildImp.exists): checkImportAlternatives(wildImp, WildImport, ctx)(using outer)
                                else:
                                    updateUnimported()
                                    loop(ctx)(using outer)
                            else:
                                updateUnimported()
                                loop(ctx)(using outer)
                        else: loop(ctx)(using outer)

            # begin findRefRecur
            loop(NoContext)

        # Root imports hidden during this lookup should not affect later lookups.
        savedUnimported = unimported
        unimported := Set.empty
        try: findRefRecur(NoType, BindingPrec.NothingBound, NoContext)
        finally: unimported := savedUnimported

    # If a reference is in the context, it is already trackable at the point we add it.
    # Hence, we don't use isTracked in the next line, because checking use out of order is enough.
    private def nonNullPart(ref: TermRef)(using Context): Option[Type] =
        """ If `ref` is a trackable `TermRef` of an `OrNull` type that flow typing has
            identified as non-null at this point, returns `Some(tpnn)` where `tpnn` is
            the non-null leg. Otherwise returns `None`.
        """
        if ctx.explicitNulls and ctx.notNullInfos.impliesNotNull(ref) and not ref.usedOutOfOrder:
            match ref:
            case OrNull(tpnn): Some(tpnn)
            case _: `None`
        else: `None`

    open def toNotNullTermRef(tree: Tree, pt: Type)(using Context): Tree =
        """ If `tree`'s type is a `TermRef` identified by flow typing to be non-null, then
            cast away `tree`s nullability. Otherwise, `tree` remains unchanged.

            Example:
            If x is a trackable reference and we know x is not null at this point,
            `(x: T | Null) => x.$asInstanceOf$[x.type & T]`.
        """
        match tree.tpe:
        case (ref: TermRef) if pt != LhsProto and pt != SingletonTypeProto:  # Ensure it is not the lhs of Assign
            match nonNullPart(ref):
            case Some(tpnn): tree.cast(AndType(ref, tpnn))
            case `None`: tree
        case _: tree

    open def toNotNullSingletonTypeTree(tree: SingletonTypeTree)(using Context): Tree =
        """ If `tree` is a singleton type tree whose ref is identified by flow typing to be
            non-null, wrap it in an `&`-typed `AppliedTypeTree` carrying the non-null leg,
            so the resulting type is `ref.type & tpnn`. The inner singleton tree's ref is
            left unintersected, so PostTyper's realizability check on `ref.tpe` (which
            rejects AndTypes containing parameter `TermRef`s as non-concrete) still passes.
        """
        match tree.ref.tpe:
        case (ref: TermRef):
            match nonNullPart(ref):
            case Some(tpnn):
                typed:
                    untpd.makeAndType(untpd.TypedSplice(tree), untpd.TypedSplice(TypeTree(tpnn))).withSpan(tree.span)
            case `None`: tree
        case _: tree

    open def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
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
        else if ctx.mode.isQuotedPattern:
            if untpd.isVarPattern(tree) and name.isTypeName: return typedQuotedTypeVar(tree, pt)
        # Shortcut for the root package, this is not just a performance
        # optimization, it also avoids forcing imports thus potentially avoiding
        # cyclic references.
        if name == nme.ROOTPKG: return checkLegalValue(tree.withType(defn.RootPackage.termRef), pt)

        rawType =
            saved1 = unimported
            saved2 = foundUnderScala2
            unimported := Set.empty
            foundUnderScala2 := NoType
            try:
                found = findRef(name, pt, EmptyFlags, EmptyFlags, tree.srcPos)
                if foundUnderScala2.exists and not (foundUnderScala2 =:= found):
                    report.migrationWarning(
                        em"Name resolution will change.\n              | currently selected                          : {foundUnderScala2}\n              | in the future, without -source 3.0-migration: {found}",
                        tree.srcPos
                    )
                    foundUnderScala2
                else: found
            finally:
                unimported := saved1
                foundUnderScala2 := saved2

        def checkNotShadowed(ownType: Type): Type =
            """ Normally, returns `ownType` except if `ownType` is a constructor proxy,
                and there is another shadowed type accessible with the same name that is not:
                  - if the prototype is an application:
                    - if the shadowed type has a method alternative or an apply method,
                      issue an ambiguity error
                    - otherwise again return `ownType`
                  - if the prototype is not an application, return the shadowed type
            """
            match ownType:
            case (ownType: TermRef) if ownType.symbol.`is`(PhantomSymbol) and not (ctx.mode.`is`(Mode.InCaptureSet) and ownType.symbol.isDummyCaptureParam):
                match findRef(name, pt, EmptyFlags, PhantomSymbol, tree.srcPos):
                case (shadowed: TermRef) if not shadowed.symbol.maybeOwner.isEmptyPackage:
                    match pt:
                    case (pt: FunOrPolyProto):
                        def err(shadowedIsApply: Boolean) =
                            report.error(ConstrProxyShadows(ownType, shadowed, shadowedIsApply), tree.srcPos)

                        if shadowed.denot.hasAltWith(sd => sd.symbol.`is`(Method, butNot = Accessor)):
                            err(shadowedIsApply = False)
                        else if shadowed.member(nme.apply).hasAltWith(_.symbol.`is`(Method, butNot = Accessor)):
                            err(shadowedIsApply = True)
                    case _: return shadowed
                case shadowed: ()
            case _: ()
            ownType

        def setType(ownType: Type): Tree =
            checkedType = checkNotShadowed(ownType)

            tree1 =
                match checkedType:
                case (checkedType: NamedType) if not prefixIsElidable(checkedType):
                    ref(checkedType).withSpan(tree.span).withAttachmentsFrom(tree)
                case _:
                    def isScalaModuleRef =
                        match checkedType:
                        case (moduleRef: TypeRef) if moduleRef.symbol.`is`(ModuleClass, butNot = JavaDefined): True
                        case _: False

                    if ctx.isJava and isScalaModuleRef:
                        cpy.Ident(tree)(tree.name.unmangleClassName).withType(checkedType)
                    else: tree.withType(checkedType)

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

        val localExtensionSelection: untpd.Tree =
            var select: untpd.Tree := EmptyTree
            if ctx.mode.`is`(Mode.InExtensionMethod):
                match rawType:
                case (rawType: TermRef) if rawType.denot.hasAltWith(_.symbol.`is`(ExtensionMethod)) and not pt.isExtensionApplyProto:
                    xmethod = ctx.owner.enclosingExtensionMethod
                    xparam = leadParamOf(xmethod)
                    if rawType.denot.hasAltWith(alt => alt.symbol.`is`(ExtensionMethod) and alt.symbol.extensionParam.span == xparam.span):  # forces alt.symbol (which might be xmethod)
                        select := untpd.cpy.Select(tree)(untpd.ref(xparam), name)
                case _: ()
            select

        if not localExtensionSelection.isEmpty: typed(localExtensionSelection, pt)
        else if rawType.exists:
            ref = setType(ensureAccessible(rawType, superAccess = False, tree.srcPos))
            withOriginalName(ref, name)
        else if name == nme._scope:
            # gross hack to support current xml literals.
            # awaiting a better implicits based solution for library-supported xml
            ref(defn.XMLTopScopeModule.termRef)
        else if name.toTermName == nme.ERROR: setType(UnspecifiedErrorType)
        else if ctx.owner.isConstructor and not ctx.owner.isPrimaryConstructor and ctx.owner.owner.unforcedDecls.lookup(tree.name).exists:
            #[ we are in the arguments of a this(...) constructor call ]# errorTree(tree, em"{tree} is not accessible from constructor arguments")
        else: errorTree(tree, MissingIdent(tree, kind, name, pt))
    end typedIdent

    open def checkValue(tree: Tree)(using Context): Tree =
        sym = tree.tpe.termSymbol
        if sym.isNoValue and not ctx.isJava:
            if sym.`is`(Package) and tree.tpe.member(nme.PACKAGE).hasAltWith(_.symbol.isPackageObject):
                # The feature is in preview for 3.10
                Feature.checkPreviewFeature("package object values", tree.srcPos)
                typed(untpd.Select(untpd.TypedSplice(tree), nme.PACKAGE))
            else:
                report.error(SymbolIsNotAValue(sym), tree.srcPos)
                tree
        else: tree

    open def checkValue(tree: Tree, proto: Type)(using Context): Tree =
        """ Check that `tree` refers to a value, unless `tree` is selected or applied
            (singleton types x.type don't count as selections).
        """
        match tree:
        case (tree: RefTree) if tree.name.isTermName:
            match proto:
            case (_: SelectionProto) if proto `ne` SingletonTypeProto: tree  # no value check
            case (_: FunOrPolyProto): tree  # no value check
            case _: checkValue(tree)
        case _: tree

    #[protected]# open def checkLegalValue(tree: Tree, pt: Type)(using Context): Tree =
        """ (1) If this reference is neither applied nor selected, check that it does
                not refer to a package or Java companion object.
            (2) Check that a stable identifier pattern is indeed stable (SLS 8.1.5)
        """
        tree1 = checkValue(tree, pt)
        if:
            ctx.mode.`is`(Mode.Pattern) and not tree1.isType and not pt.isInstanceOf[ApplyingProto] and not:
                tree1.tpe.matchWith:
                    case (tp: NamedType):
                        tp.denot.hasAltWith(_.symbol.isStableMember and tp.prefix.isStable or tp.info.isStable)
                    case tp: tp.isStable and not isWildcardArg(tree1)
        : report.error(StableIdentPattern(tree1, pt), tree1.srcPos)
        tree1

    open def typedSelectWithAdapt(tree0: untpd.Select, pt: Type, qual: Tree)(using Context): Tree =
        selName = tree0.name
        tree = cpy.Select(tree0)(qual, selName)
        superAccess = qual.isInstanceOf[Super]
        rawType = selectionType(tree, qual)

        def tryType(tree: untpd.Select, qual: Tree, rawType: Type) =
            checkedType = accessibleType(rawType, superAccess)
            # If regular selection is typeable, we are done
            if checkedType.exists:
                select = toNotNullTermRef(assignType(tree, checkedType), pt)
                if selName.isTypeName: checkStable(qual.tpe, qual.srcPos, "type prefix")
                ConstFold(checkLegalValue(select, pt))
            else: EmptyTree

        # Otherwise, simplify `m.apply(...)` to `m(...)`
        def trySimplifyApply() =
            if selName == nme.apply and qual.tpe.widen.isInstanceOf[MethodType]: qual else: EmptyTree

        # Otherwise, if there's a simply visible type variable in the result, try again
        # with a more defined qualifier type. There's a second trial where we try to instantiate
        # all type variables in `qual.tpe.widen`, but that is done only after we search for
        # extension methods or conversions.
        def tryInstantiateTypeVar() =
            if couldInstantiateTypeVar(qual.tpe.widen): typedSelectWithAdapt(tree, pt, qual) else: EmptyTree

        # Otherwise, heal member selection on an opaque reference,
        # reusing the logic in TypeComparer.
        def tryLiftToThis() =
            wtp = qual.tpe.widen
            liftedTp = comparing(_.liftToThis(wtp))
            if liftedTp `ne` wtp:
                qual1 = qual.cast(liftedTp)
                tree1 = cpy.Select(tree0)(qual1, selName)
                rawType1 = selectionType(tree1, qual1)
                adapted = tryType(tree1, qual1, rawType1)
                if not adapted.isEmpty and sourceVersion == `3.6-migration`:
                    adaptedOld = tryExt(tree, qual)
                    if not adaptedOld.isEmpty:
                        symOld = adaptedOld.symbol

                        underlying =
                            match liftedTp:
                            case (tp: TypeProxy): i" {tp.translucentSuperType}"
                            case _: ""

                        report.migrationWarning(
                            em"Previously this selected the extension {symOld}{symOld.showExtendedLocation}\n                  |Now it selects {selName} on the opaque type's underlying type{underlying}\n                  |\n                  |You can change this back by selecting {adaptedOld}\n                  |Or by defining the extension method outside of the opaque type's scope.\n                  |",
                            tree0
                        )
                adapted
            else: EmptyTree

        # Otherwise, try to expand a named tuple selection
        def tryNamedTupleSelection() =
            namedTupleElems = qual.tpe.widenDealias.namedTupleElementTypes(True)
            nameIdx = namedTupleElems.indexWhere(_._1 == selName)
            if nameIdx >= 0 and sourceVersion.enablesNamedTuples:
                if namedTupleElems.forall(_._1 != nme.apply):
                    typed(
                        untpd.Apply(untpd.Select(untpd.TypedSplice(qual), nme.apply), untpd.Literal(Constant(nameIdx))),
                        pt
                    )
                else:
                    report.error(
                        em"Named tuples that define an `apply` field do not allow field selection.\n                |The `apply` field should be renamed to something else.",
                        tree0.srcPos
                    )
                    EmptyTree
            else: EmptyTree

        # Otherwise, map combinations of A *: B *: .... EmptyTuple with nesting levels <= 22
        # to the Tuple class of the right arity and select from that one
        def trySmallGenericTuple(qual: Tree, withCast: Boolean) =
            tp = qual.tpe.widenTermRefExpr
            tpNormalized = tp.normalizedTupleType
            if tp `ne` tpNormalized:
                if withCast: typedSelectWithAdapt(tree, pt, qual.cast(tpNormalized))
                else: typedSelectWithAdapt(tree, pt, qual)
            else: EmptyTree

        # Otherwise try an extension or conversion
        def tryExt(tree: untpd.Select, qual: Tree) =
            if selName.isTermName:
                tryExtensionOrConversion(
                    tree,
                    pt,
                    IgnoredProto(pt),
                    qual,
                    ctx.typerState.ownedVars,
                    self,
                    inSelect = True
                )
            else: EmptyTree

        # Otherwise, under magic, if selector is `$spec`, convert to spec string representation.
        def trySpecString(tree: untpd.Select, qual: Tree) =
            if selName == nme.SPEC: ref(defn.Compiletime_spec).appliedTo(qual).withSpan(tree.span)
            else: EmptyTree

        # Otherwise, try a GADT approximation if we're trying to select a member
        def tryGadt() =
            if ctx.gadt.isNarrowing:
                # Member lookup cannot take GADTs into account b/c of cache, so we
                # approximate types based on GADT constraints instead. For an example,
                # see MemberHealing in gadt-approximation-interaction.scala.
                wtp = qual.tpe.widen
                gadts.println(i"Trying to heal member selection by GADT-approximating {wtp}")
                gadtApprox = Inferencing.approximateGADT(wtp)
                gadts.println(i"GADT-approximated {wtp} ~~ {gadtApprox}")
                qual1 = qual.cast(gadtApprox)
                tree1 = cpy.Select(tree0)(qual1, selName)
                tryType(tree1, qual1, selectionType(tree1, qual1)).orElse(trySmallGenericTuple(qual1, withCast = False)).orElse:
                    tryExt(tree1, qual1)
            else: EmptyTree

        # Otherwise, if there are uninstantiated type variables in the qualifier type,
        # instantiate them and try again
        def tryDefineFurther() =
            if canDefineFurther(qual.tpe.widen): typedSelectWithAdapt(tree, pt, qual) else: EmptyTree

        def dynamicSelect(pt: Type) =
            tree2 = cpy.Select(tree0)(untpd.TypedSplice(qual), selName)
            if pt.isInstanceOf[FunOrPolyProto] or pt == LhsProto: assignType(tree2, TryDynamicCallType)
            else: typedDynamicSelect(tree2, Nil, pt)

        # Otherwise, if the qualifier derives from class Dynamic, expand to a
        # dynamic dispatch using selectDynamic or applyDynamic
        def tryDynamic() =
            if qual.tpe.derivesFrom(defn.DynamicClass) and selName.isTermName and not isDynamicExpansion(tree):
                dynamicSelect(pt)
            else: EmptyTree

        # Otherwise, if the qualifier derives from class Selectable,
        # and the selector name matches one of the element of the `Fields` type member,
        # and the selector is not assigned to,
        # expand to a typed dynamic dispatch using selectDynamic wrapped in a cast
        def trySelectable() =
            if qual.tpe.derivesFrom(defn.SelectableClass) and not isDynamicExpansion(tree) and pt != LhsProto:
                pre = if not TypeOps.isLegalPrefix(qual.tpe): SkolemType(qual.tpe) else: qual.tpe
                fieldsType = pre.select(tpnme.Fields).widenDealias.simplified
                fields = fieldsType.namedTupleElementTypes(True)
                typr.println(i"try dyn select {qual}, {selName}, {fields}")
                match fields.find(_._1 == selName):
                case Some((_, fieldType)):
                    dynSelected = dynamicSelect(fieldType)
                    match dynSelected:
                    case Apply(sel: Select, _) if not sel.symbol.exists:
                        # Reject corner case where selectDynamic needs annother selectDynamic to be called. E.g. as in neg/unselectable-fields.scala.
                        report.error(
                            i"Cannot use selectDynamic here since it needs another selectDynamic to be invoked",
                            tree.srcPos
                        )
                    case _: ()
                    adapt(dynSelected, defn.AnyType).ensureConforms(fieldType)
                case _: EmptyTree
            else: EmptyTree

        # Otherwise, if the qualifier is a context bound companion, handle
        # by selecting a witness in typedCBSelect
        def tryCBCompanion() =
            if qual.tpe.isContextBoundCompanion: typedCBSelect(tree0, pt, qual) else: EmptyTree

        # Otherwise, report an error
        def reportAnError() =
            assignType(tree, match rawType:
                case (rawType: NamedType): inaccessibleErrorType(rawType, superAccess, tree.srcPos)
                case _: notAMemberErrorType(tree, qual, pt)
            )

        tryType(tree, qual, rawType).orElse(trySimplifyApply()).orElse(tryInstantiateTypeVar()).orElse(tryLiftToThis()).orElse(tryNamedTupleSelection()).orElse(trySmallGenericTuple(qual, withCast = True)).orElse(tryExt(tree, qual)).orElse(trySpecString(tree, qual)).orElse(tryGadt()).orElse(tryDefineFurther()).orElse(tryDynamic()).orElse(trySelectable()).orElse(tryCBCompanion()).orElse:
            reportAnError()
    end typedSelectWithAdapt

    open def typedCBSelect(tree: untpd.Select, pt: Type, qual: Tree)(using Context): Tree =
        """ Expand a selection A.m on a context bound companion A with type
            `<context-bound-companion>[ref_1 | ... | ref_N]` as described by
            Step 3 of the doc comment of annotation.internal.WitnessNames.
            @return   the best alternative if it exists,
                      or EmptyTree if no witness admits selecting with the given name,
                      or EmptyTree and report an ambiguity error of there are several
                      possible witnesses and no selection is better than the other
                      according to the critera given in Step 3.
        """
        type Alts = List[(#[prev: ]# Tree, #[prevState: ]# TyperState, #[prevWitness: ]# TermRef)]

        def compareAlts(alt1: Tree, alt2: Tree, wit1: TermRef, wit2: TermRef): Int =
            """ Compare two alternative selections `alt1` and `alt2` from witness types
                `wit1`, `wit2` according to the 3 criteria in Step 3 of the doc comment
                of annotation.internal.WitnessNames. I.e.

                    alt1 = qual1.m, alt2 = qual2.m, qual1: wit1, qual2: wit2

                @return  1   if 1st alternative is preferred over 2nd
                        -1   if 2nd alternative is preferred over 1st
                         0   if neither alternative is preferred over the other
            """
            cmpPrefix = compare(wit1, wit2, preferGeneral = True)
            typr.println(i"compare witnesses {wit1}: {wit1.info}, {wit2}: {wit2.info} = {cmpPrefix}")
            if cmpPrefix != 0: cmpPrefix
            else:
                match (alt1.tpe, alt2.tpe):
                case (tp1: TypeRef, tp2: TypeRef): if tp1.dealias == tp2.dealias: 1 else: 0
                case (tp1: TermRef, tp2: TermRef):
                    if tp1.info.isSingleton and (tp1 `frozen_=:=` tp2): 1 else: compare(tp1, tp2, preferGeneral = False)
                case (tp1: TermRef, _): 1  # should not happen, but prefer TermRefs over others
                case (_, tp2: TermRef): -1
                case _: 0

        def tryAlts(prevs: Alts, witnesses: Type): Alts =
            """ Find the set of maximally preferred alternatives among `prevs` and
                alternatives referred to by `witnesses`.
                @param prevs      a list of (ref tree, typer state, term ref) tripls that
                                  represents previously identified alternatives
                @param witnesses  a type of the form `isContextBoundCompanion` containing references
                                  still to be considered.
            """
            match witnesses.widen:
            case AndType(wit1, wit2): tryAlts(tryAlts(prevs, wit1), wit2)
            case AppliedType(_, List(witness: TermRef)):
                altQual = tpd.ref(witness).withSpan(qual.span)
                altCtx = ctx.fresh.setNewTyperState()
                alt = typedSelectWithAdapt(tree, pt, altQual)(using altCtx)
                def current = (alt, altCtx.typerState, witness)
                if altCtx.reporter.hasErrors: prevs
                else:
                    comparisons =
                        prevs.map((prevTree, prevState, prevWitness) => compareAlts(prevTree, alt, prevWitness, witness))

                    if comparisons.exists(_ == 1): prevs
                    else:
                        current :: prevs.zip(comparisons).collect:
                            case (prev, cmp) if cmp != -1: prev

        match tryAlts(Nil, qual.tpe):
        case Nil: EmptyTree
        case ((bestTree, bestState, _) as best) :: Nil:
            bestState.commit()
            bestTree
        case multiAlts:
            report.error(
                em"Ambiguous witness reference. None of the following alternatives is more specific than the other:\n              |{multiAlts.map((alt, _, witness) => i"\n  {witness}.{tree.name}: {alt.tpe.widen}")}",
                tree.srcPos
            )
            EmptyTree
    end typedCBSelect

    open def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree =
        record("typedSelect")

        def typeSelectOnTerm(using Context): Tree =
            if ctx.isJava:
                # permitted selection depends on Java context (type or expression).
                # we don't propagate (as a mode) whether a.b.m is a type name; OK since we only see type contexts.
                # to allow correct selections, approximate by fallback for x.y: take x as class or (rooted) package.
                def tryQualFallback(qual: untpd.Ident, name: Name)(using Context): Tree =
                    qualTpe =
                        match findRef(name.toTypeName, WildcardType, EmptyFlags, EmptyFlags, qual.srcPos):
                        case (tpe: NamedType) if tpe.symbol.isClass: tpe
                        case _:
                            maybePackage = defn.RootPackage.info.member(name)
                            if maybePackage.exists: maybePackage.info else: NoType

                    if qualTpe.exists: javaSelection(assignType(cpy.Ident(qual)(name), qualTpe))
                    else: errorTree(tree, em"no class or package to resolve `{name}`")
                    # just fail fallback

                def tryQual(qual: untpd.Tree)(using Context): Tree =
                    javaSelection(typedExpr(qual, shallowSelectionProto(tree.name, pt, self, tree.nameSpan)))

                match tree.qualifier:
                case Ident(name) as qual: tryAlternatively(tryQual(qual))(tryQualFallback(qual, name))
                case qual: tryQual(qual)
            else:
                qual = typedExpr(tree.qualifier, shallowSelectionProto(tree.name, pt, self, tree.nameSpan))
                typedSelectWithAdapt(tree, pt, qual).withSpan(tree.span).computeNullable()

        def javaSelection(qual: Tree)(using Context) =
            match qual:
            case Ident(name) as id if id.symbol.`is`(Package) and not id.symbol.owner.isRoot:
                rooted = defn.RootPackage.info.member(name)
                qual1 = if rooted.exists: assignType(cpy.Ident(id)(name), rooted.info) else: qual
                assignType(cpy.Select(tree)(qual1, tree.name), qual1)
            case _:
                tree1 = assignType(cpy.Select(tree)(qual, tree.name), qual)
                match tree1.tpe:
                case (moduleRef: TypeRef) if moduleRef.symbol.`is`(ModuleClass, butNot = JavaDefined):
                    # handle unmangling of module names (Foo$ -> Foo[ModuleClass])
                    cpy.Select(tree)(qual, tree.name.unmangleClassName).withType(moduleRef)
                case _: tree1

        def tryJavaSelectOnType(using Context): Tree =
            match tree.qualifier:
            case Select(qual, name) as sel:
                qual1 = untpd.cpy.Select(sel)(qual, name.toTypeName)
                qual2 = typedType(qual1, WildcardType)
                javaSelection(qual2)
            case Ident(name) as id:
                qual1 = untpd.cpy.Ident(id)(name.toTypeName)
                qual2 = typedType(qual1, WildcardType)
                javaSelection(qual2)
            case _: errorTree(tree, em"cannot convert to type selection")  # will never be printed due to fallback

        def warnUnnecessaryNN(tree: Tree): Unit =
            if ctx.explicitNulls:
                symbol = tree.symbol
                if symbol.exists and symbol.owner == defn.ScalaPredefModuleClass and symbol.name == nme.nn:
                    match tree:
                    case Apply(_, args):
                        if (args.head.tpe.isNotNull):
                            report.warning(UnnecessaryNN("qualifier is already not null", args.head.sourcePos), tree)
                        if pt.admitsNull:
                            report.warning(UnnecessaryNN("expected type admits null", args.head.sourcePos), tree)
                    case _: ()

        tree1 =
            if (tree.qualifier.isType):
                qual1 = typedType(tree.qualifier, shallowSelectionProto(tree.name, pt, self, tree.nameSpan))
                assignType(cpy.Select(tree)(qual1, tree.name), qual1)
            else if (ctx.isJava and tree.name.isTypeName):
                # scala/bug#3120 Java uses the same syntax, A.B, to express selection from the
                # value A and from the type A. We have to try both. (possibly exponential bc of qualifier retyping)
                tryAlternatively(typeSelectOnTerm)(tryJavaSelectOnType)
            else: typeSelectOnTerm

        warnUnnecessaryNN(tree1)
        tree1

    open def typedThis(tree: untpd.This)(using Context): Tree =
        record("typedThis")
        res = assignType(tree)
        if res.tpe.typeSymbol.name.isTopLevelPackageObjectName:
            report.error(em"Top-level definitions cannot refer to {hl("this")}", tree)
        res

    open def typedSuper(tree: untpd.Super, pt: Type)(using Context): Tree =
        qual1 = typed(tree.qual)
        enclosingInlineable = ctx.owner.ownersIterator.findSymbol(_.isInlineMethod)
        if (enclosingInlineable.exists and not PrepareInlineable.isLocal(qual1.symbol, enclosingInlineable)):
            report.error(SuperCallsNotAllowedInlineable(enclosingInlineable), tree.srcPos)
        match pt:
        case (pt: SelectionProto) if pt.name.isTypeName: qual1  # don't do super references for types; they are meaningless anyway
        case _: assignType(cpy.Super(tree)(qual1, tree.mix), qual1)

    #[protected]# open def defaultWholeNumber(digits: String, radix: Int)(using Context): Constant =
        """ The constant of a whole number literal whose expected type determines
            no other numeric type. May throw a `FromDigitsException`.
        """
        Constant(scala.util.FromDigits.intFromDigits(digits, radix))

    open def typedNumber(tree: untpd.Number, pt: Type)(using Context): Tree =
        from scala.util.FromDigits import *
        from .untpd.NumberKind import *
        record("typedNumber")
        digits = tree.digits
        target = pt.dealias

        def lit[T](value: T)(using Constant.ValueToConstant[T]) =
            Literal(Constant.fromValue(value)).withSpan(tree.span).withAttachmentsFrom(tree)

        try:
            # Special case primitive numeric types
            if (target.isRef(defn.IntClass) or target.isRef(defn.CharClass) or target.isRef(defn.ByteClass) or target.isRef(defn.ShortClass)):
                match tree.kind:
                case Whole(radix): return lit(intFromDigits(digits, radix))
                case _: ()
            else if (Feature.genericNumberLiteralsEnabled and target.isRef(defn.LongClass)):
                match tree.kind:
                case Whole(radix):
                    long = longFromDigits(digits, radix)
                    try:
                        if long != intFromDigits(digits, radix).toLong:
                            report.warning(LossyWideningConstantConversion(defn.IntType, target), tree.srcPos)
                    except FromDigitsException: ()
                    # check only when int would have succeeded
                    return lit(long)
                case _: ()
            else if (target.isRef(defn.FloatClass)):
                match tree.kind:
                case Whole(16): ()  # cant parse hex literal as float
                case _:
                    float = floatFromDigits(digits)
                    if digits.toIntOption.exists(_ != float.toInt):
                        report.warning(LossyWideningConstantConversion(defn.IntType, target), tree.srcPos)
                    else if doubleFromDigits(digits) != float:
                        report.warning(LossyWideningConstantConversion(defn.DoubleType, target), tree.srcPos)
                    return lit(float)
            else if (target.isRef(defn.DoubleClass)):
                match tree.kind:
                case Whole(16): ()  # cant parse hex literal as double
                case _: return lit(doubleFromDigits(digits))
            else if Feature.genericNumberLiteralsEnabled and target.isValueType and isFullyDefined(target, ForceDegree.none):
                # If expected type is defined with a FromDigits instance, use that one
                fromDigitsCls =
                    match tree.kind:
                    case Whole(10): defn.FromDigitsClass
                    case Whole(_): defn.FromDigits_WithRadixClass
                    case Decimal: defn.FromDigits_DecimalClass
                    case Floating: defn.FromDigits_FloatingClass

                match inferImplicit(fromDigitsCls.typeRef.appliedTo(target), EmptyTree, tree.span):
                case SearchSuccess(arg, _, _, _):
                    fromDigits = untpd.Select(untpd.TypedSplice(arg), nme.fromDigits).withSpan(tree.span)
                    firstArg = Literal(Constant(digits))

                    otherArgs =
                        match tree.kind:
                        case Whole(r) if r != 10: Literal(Constant(r)) :: Nil
                        case _: Nil

                    var app: untpd.Tree := untpd.Apply(fromDigits, firstArg :: otherArgs)
                    if (ctx.mode.`is`(Mode.Pattern)): app := untpd.Block(Nil, app)
                    return typed(app, pt)
                case _: ()
            # Otherwise convert to Int or Double according to digits format
            match tree.kind:
            case Whole(radix):
                Literal(defaultWholeNumber(digits, radix)).withSpan(tree.span).withAttachmentsFrom(tree)
            case _: lit(doubleFromDigits(digits))
        except FromDigitsException as ex:
            report.error(ex.getMessage.nn, tree.srcPos)
            match tree.kind:
            case Whole(_): lit(0)
            case _: lit(0.0)

    open def typedLiteral(tree: untpd.Literal)(using Context): Tree =
        tree1 = assignType(tree)
        if (ctx.mode.`is`(Mode.Type)): tpd.SingletonTypeTree(tree1) else: tree1  # this ensures that tree is classified as a type tree

    open def typedNew(tree: untpd.New, pt: Type)(using Context): Tree =
        match tree.tpt:
        case (templ: untpd.Template):
            from .untpd import *
            var templ1 := templ

            def isEligible(tp: Type) =
                tp.exists and not tp.typeSymbol.`is`(Final) and (not tp.isTopType or tp.isAnyRef)
            # Object is the only toplevel class that can be instantiated

            if templ1.parents.isEmpty and isFullyDefined(pt, ForceDegree.flipBottom) and isSkolemFree(pt) and isEligible(pt.underlyingClassRef(refinementOK = Feature.enabled(modularity))):
                templ1 := cpy.Template(templ)(parents = untpd.TypeTree(pt) :: Nil)
            for case (parent: RefTree) in templ1.parents:
                typedAhead(parent, tree => inferTypeParams(typedType(tree), pt))
            anon = tpnme.ANON_CLASS
            clsDef = TypeDef(anon, templ1).withFlags(Final | Synthetic)
            typed(cpy.Block(tree)(clsDef :: Nil, New(Ident(anon), Nil).withSpan(tree.span)), pt)
        case _:
            var tpt1 := typedType(tree.tpt)
            if ctx.mode.isQuotedPattern and tpt1.tpe.typeSymbol.isAllOf(Synthetic | Case):
                errorTp = errorType(CannotInstantiateQuotedTypeVar(tpt1.tpe.typeSymbol), tpt1.srcPos)
                return cpy.New(tree)(tpt1).withType(errorTp)
            tsym = tpt1.tpe.underlyingClassRef(refinementOK = False).typeSymbol
            if tsym.`is`(Package): report.error(em"{tsym} cannot be instantiated", tpt1.srcPos)
            tpt1 := tpt1.withType(ensureAccessible(tpt1.tpe, superAccess = False, tpt1.srcPos))
            match tpt1:
            case AppliedTypeTree(_, targs):
                for case (targ: TypeBoundsTree) in targs:
                    report.error(WildcardOnTypeArgumentNotAllowedOnNew(), targ.srcPos)
            case _: ()
            assignType(cpy.New(tree)(tpt1), tpt1)

    open def typedTyped(tree: untpd.Typed, pt: Type)(using Context): Tree =
        #[  Handles three cases:
         *  @param  ifPat    how to handle a pattern (_: T)
         *  @param  ifExpr   how to handle an expression (e: T)
         *  @param  wildName what name `w` to use in the rewriting of
         *                   (x: T) to (x @ (w: T)). This is either `_` or `_*`.
        ]#
        def cases(ifPat: => Tree, ifExpr: => Tree, wildName: TermName) =
            match tree.expr:
            case (id: untpd.Ident) if (ctx.mode `is` Mode.Pattern):
                if (id.name == nme.WILDCARD or id.name == nme.WILDCARD_STAR): ifPat
                else:
                    from .untpd import *
                    typed(Bind(id.name, Typed(Ident(wildName), tree.tpt)).withSpan(tree.span), pt)
            case _: ifExpr

        def ascription(tpt: Tree, isWildcard: Boolean) =
            underlyingTreeTpe =
                if (isRepeatedParamType(tpt)): TypeTree(defn.SeqType.appliedTo(pt :: Nil)) else: tpt

            expr1 =
                if isWildcard: tree.expr.withType(underlyingTreeTpe.tpe)
                else:
                    if underlyingTreeTpe.tpe.isRef(defn.UnitClass):
                        untpd.unsplice(tree.expr).putAttachment(AscribedToUnit, ())
                    typed(tree.expr, underlyingTreeTpe.tpe.widenSkolem)

            assignType(cpy.Typed(tree)(expr1, tpt), underlyingTreeTpe)

        if (untpd.isSpread(tree)):
            def fromRepeated(pt: Type): Type =
                match pt:
                case FlexibleType(hi) as pt: pt.derivedFlexibleType(fromRepeated(hi))
                case _:
                    if ctx.mode.isQuotedPattern:
                        # FIXME(#8680): Quoted patterns do not support Array repeated arguments
                        pt.translateFromRepeated(toArray = False, translateWildcard = True)
                    else:
                        pt.translateFromRepeated(toArray = False, translateWildcard = True) | pt.translateFromRepeated(toArray = True, translateWildcard = True)

            def typedSpreadExpr =
                # A sequence argument `xs*` can be either a `Seq[T]` or an `Array[_ <: T]`,
                # irrespective of whether the method we're calling is a Java or Scala method,
                # so the expected type is the union `Seq[T] | Array[_ <: T]`.
                ptArg = fromRepeated(pt)
                expr0 = typedExpr(tree.expr, ptArg)

                expr1 =
                    if ctx.explicitNulls and (not ctx.mode.`is`(Mode.Pattern)):
                        if expr0.tpe.isNullType:
                            # If the type of the argument is `Null`, we cast it to array directly.
                            expr0.cast(pt.translateParameterized(defn.RepeatedParamClass, defn.ArrayClass))
                        else:
                            # We need to make sure its type is no longer nullable
                            expr0.castToNonNullable
                    else: expr0

                fromCls = if expr1.tpe.derivesFrom(defn.ArrayClass): defn.ArrayClass else: defn.SeqClass
                tpt1 = TypeTree(expr1.tpe.widen.translateToRepeated(fromCls)).withSpan(tree.tpt.span)
                assignType(cpy.Typed(tree)(expr1, tpt1), tpt1)

            cases(
                ifPat = ascription(TypeTree(defn.RepeatedParamType.appliedTo(pt)), isWildcard = True),
                ifExpr = typedSpreadExpr,
                wildName = nme.WILDCARD_STAR
            )
        else:
            def typedTpt = checkSimpleKinded(typedType(tree.tpt, mapPatternBounds = True))

            def handlePattern: Tree =
                tpt1 = typedTpt
                if not ctx.isAfterTyper and pt != defn.ImplicitScrutineeTypeRef:
                    withMode(Mode.GadtConstraintInference)(TypeComparer.constrainPatternType(tpt1.tpe, pt))
                matched = ascription(tpt1, isWildcard = True)
                # special case for an abstract type that comes with a class tag
                result = tryWithTypeTest(matched, pt)
                if (result `eq` matched) and pt != defn.ImplicitScrutineeTypeRef and not (pt <:< tpt1.tpe):
                    # no check for matchability if TestTest was applied
                    checkMatchable(pt, tree.srcPos, pattern = True)
                result

            cases(
                ifPat = handlePattern,
                ifExpr = ascription(typedTpt, isWildcard = False),
                wildName = nme.WILDCARD
            )

    open def tryWithTypeTest(tree: Typed, pt: Type)(using Context): Tree =
        """ For a typed tree `e: T`, if `T` is an abstract type for which an implicit type test or class tag `tt`
            exists, rewrite to `tt(e)`.
            @pre We are in pattern-matching mode (Mode.Pattern)
        """
        def withTag(tpe: Type): Option[Tree] =
            require(ctx.mode.`is`(Mode.Pattern))
            match withoutMode(Mode.Pattern)(inferImplicit(tpe, EmptyTree, tree.tpt.span)):
            case SearchSuccess(clsTag, _, _, _):
                withMode(Mode.InTypeTest):
                    Some(typed(untpd.Apply(untpd.TypedSplice(clsTag), untpd.TypedSplice(tree.expr)), pt))
            case _: `None`

        def tagged(tpe: Type) =
            tag =
                withTag(defn.TypeTestClass.typeRef.appliedTo(pt, tpe)).orElse(withTag(defn.ClassTagClass.typeRef.appliedTo(tpe))).getOrElse:
                    tree

            if tag.symbol.maybeOwner == defn.ClassTagClass and config.Feature.sourceVersion.isAtLeast(config.SourceVersion.future):
                report.warning(
                    "Use of `scala.reflect.ClassTag` for type testing may be unsound. Consider using `scala.reflect.TypeTest` instead.",
                    tree.srcPos
                )
            tag

        match tree.tpt.tpe.dealias:
        case AppliedType(tref: TypeRef, _) as tpe if not tref.symbol.isClass and not ctx.isAfterTyper and not (tpe =:= pt):
            tagged(tpe)
        case (tref: TypeRef) if not tref.symbol.isClass and not ctx.isAfterTyper and not (tref =:= pt):
            tagged(tref)
        case _: tree

    open def typedNamedArg(tree: untpd.NamedArg, pt: Type)(using Context): NamedArg =
        #[ Special case for resolving types for arguments of an annotation defined in Java.
         * It allows that value of any type T can appear in positions where Array[T] is expected.
         * For example, both `@Annot(5)` and `@Annot({5, 6}) are viable calls of the constructor
         * of annotation defined as `@interface Annot { int[] value() }`
         * We assume that calling `typedNamedArg` in context of Java implies that we are dealing
         * with annotation constructor, as named arguments are not allowed anywhere else in Java.
         * Under explicit nulls, the pt could be nullable. We need to strip `Null` type first.
        ]#
        arg1 =
            match pt.stripNull():
            case AppliedType(a, typ :: Nil) if ctx.isJava and a.isRef(defn.ArrayClass):
                tryAlternatively(typed(tree.arg, pt)):
                    elemTp = untpd.TypedSplice(TypeTree(typ))
                    typed(untpd.JavaSeqLiteral(tree.arg :: Nil, elemTp), pt)
            case _: typed(tree.arg, pt)

        assignType(cpy.NamedArg(tree)(tree.name, arg1), arg1)

    open def typedAssign(tree: untpd.Assign, pt: Type)(using Context): Tree =
        match tree.lhs:
        case Apply(fn, args) as lhs: typed(untpd.Apply(untpd.Select(fn, nme.update), args :+ tree.rhs), pt)
        case untpd.TypedSplice(Apply(MaybePoly(Select(fn, app), targs), args)) if app == nme.apply:
            val rawUpdate: untpd.Tree = untpd.Select(untpd.TypedSplice(fn), nme.update)

            wrappedUpdate =
                if (targs.isEmpty): rawUpdate else: untpd.TypeApply(rawUpdate, targs `map` (untpd.TypedSplice(_)))

            appliedUpdate = untpd.Apply(wrappedUpdate, (args `map` (untpd.TypedSplice(_))) :+ tree.rhs)
            typed(appliedUpdate, pt)
        case lhs:
            locked = ctx.typerState.ownedVars
            lhsCore = typedUnadapted(lhs, LhsProto, locked)
            def lhs1 = adapt(lhsCore, LhsProto, locked)

            def reassignmentToVal =
                adapted = lhs1

                name =
                    match lhs:
                    case (nt: NameTree): nt.name  # respects import rename
                    case _: adapted.symbol.name  # other LHS such as X.x += y

                report.error(ReassignmentToVal(name, pt), tree.srcPos)
                cpy.Assign(tree)(lhsCore, typed(tree.rhs, adapted.tpe.widen)).withType(defn.UnitType)

            # allow assignments from the primary constructor to class fields
            def canAssign(sym: Symbol) =
                sym.isMutableVar or ctx.owner.isPrimaryConstructor and not sym.`is`(Method) and sym.maybeOwner == ctx.owner.owner or ctx.owner.name.`is`(TraitSetterName)
                or ctx.owner.isStaticConstructor

            def rememberNonLocalAssignToPrivate(sym: Symbol) =
                """ Mark private variables that are assigned with a prefix other than
                    the `this` type of their owner with a `annotation.internal.AssignedNonLocally`
                    annotation. The annotation influences the variance check for these
                    variables, which is done at PostTyper. It will be removed after the
                    variance check.
                """
                match lhs1:
                case Select(qual, _) if sym.`is`(Private, butNot = Local) and not sym.isAccessPrivilegedThisType(qual.tpe):
                    sym.addAnnotation(Annotation(defn.AssignedNonLocallyAnnot, lhs1.span))
                case _: ()

            match lhsCore:
            case Apply(fn, _) if fn.symbol.`is`(ExtensionMethod):
                def toSetter(fn: Tree): untpd.Tree =
                    match fn:
                    case Ident(name: TermName) as fn:
                        # We need to make sure that the prefix of this extension getter is
                        # retained when we transform it into a setter. Otherwise, we could
                        # end up resolving an unrelated setter from another extension. We
                        # transform the `Ident` into a `Select` to ensure that the prefix
                        # is retained with a `TypedSplice` (see `case Select` bellow).
                        # See tests/pos/i18713.scala for an example.
                        match fn.tpe.runtimeChecked:
                        case TermRef(qual: TermRef, _): toSetter(ref(qual).select(fn.symbol).withSpan(fn.span))
                        case TermRef(qual: ThisType, _): toSetter(This(qual.cls).select(fn.symbol).withSpan(fn.span))
                        case TermRef(NoPrefix, _): untpd.cpy.Ident(fn)(name.setterName)
                    case Select(qual, name: TermName) as fn:
                        untpd.cpy.Select(fn)(untpd.TypedSplice(qual), name.setterName)
                    case TypeApply(fn1, targs) as fn:
                        untpd.cpy.TypeApply(fn)(toSetter(fn1), targs.map(untpd.TypedSplice(_)))
                    case Apply(fn1, args) as fn:
                        result =
                            untpd.cpy.Apply(fn)(toSetter(fn1), args.map(untpd.TypedSplice(_, isExtensionReceiver = True)))

                        match fn1:
                        case Apply(_, _): #[ current apply is to implicit arguments ]# result.setApplyKind(ApplyKind.Using)
                        # Note that we cannot copy the apply kind of `fn` since `fn` is a typed
                        # tree and applyKinds are not preserved for those.
                        case _: result
                    case _: EmptyTree

                setter = toSetter(lhsCore)
                if setter.isEmpty: reassignmentToVal
                else:
                    assign = untpd.Apply(setter, tree.rhs :: Nil)
                    typed(assign, IgnoredProto(pt))
            case _:
                match lhsCore.tpe:
                case (ref: TermRef):
                    lhsVal = lhsCore.denot.suchThat(not _.`is`(Method))
                    lhsSym = lhsVal.symbol
                    if canAssign(lhsSym):
                        rememberNonLocalAssignToPrivate(lhsSym)
                        # lhsBounds: (T .. Any) as seen from lhs prefix, where T is the type of lhsSym
                        # This ensures we do the as-seen-from on T with variance -1. Test case neg/i2928.scala
                        lhsBounds = TypeBounds.lower(lhsSym.info).asSeenFrom(ref.prefix, lhsSym.owner)
                        assignType(cpy.Assign(tree)(lhs1, typed(tree.rhs, lhsBounds.loBound))).computeAssignNullable()
                    else:
                        pre = ref.prefix
                        setterName = ref.name.setterName
                        setter = pre.member(setterName)
                        match lhsCore:
                        case (lhsCore: RefTree) if setter.exists:
                            setterTypeRaw = pre.select(setterName, setter)
                            setterType = ensureAccessible(setterTypeRaw, isSuperSelection(lhsCore), tree.srcPos)
                            lhs2 = untpd.rename(lhsCore, setterName).withType(setterType)
                            typedUnadapted(untpd.Apply(untpd.TypedSplice(lhs2), tree.rhs :: Nil), WildcardType, locked)
                        case _: reassignmentToVal
                case TryDynamicCallType: typedDynamicAssign(tree, pt)
                case tpe: reassignmentToVal

    open def typedBlockStats(stats: List[untpd.Tree])(using Context): (List[tpd.Tree], Context) =
        index(stats)
        typedStats(stats, ctx.owner)

    open def typedBlock(tree: untpd.Block, pt: Type)(using Context): Tree =
        val (stats1, exprCtx) = withoutMode(Mode.Pattern)(typedBlockStats(tree.stats))
        var expr1 := typedExpr(tree.expr, pt.dropIfProto)(using exprCtx)
        # If unsafe nulls is enabled inside a block but not enabled outside
        # and the type does not conform the expected type without unsafe nulls,
        # we will cast the last expression to the expected type.
        # See: tests/explicit-nulls/pos/unsafe-block.scala
        if ctx.mode.`is`(Mode.SafeNulls) and not exprCtx.mode.`is`(Mode.SafeNulls) and pt.isValueType and not inContext(exprCtx.addMode(Mode.SafeNulls))(expr1.tpe <:< pt):
            expr1 := expr1.cast(pt)
        ensureNoLocalRefs(
            cpy.Block(tree)(stats1, expr1).withType(expr1.tpe).withNotNullInfo(stats1.foldRight(expr1.notNullInfo)(_.notNullInfo.seq(_))),
            pt,
            localSyms(stats1)
        )

    open def escapingRefs(block: Tree, localSyms: => List[Symbol])(using Context): List[NamedType] =
        lazy val locals = localSyms.toSet
        block.tpe.namedPartsWith(tp => locals.contains(tp.symbol) and not tp.isErroneous)

    #[protected]# open def ensureNoLocalRefs(tree: Tree, pt: Type, localSyms: => List[Symbol])(using Context): Tree =
        """ Ensure that an expression's type can be expressed without references to locally defined
            symbols. This is done by adding a type ascription of a widened type that does
            not refer to the locally defined symbols. The widened type is computed using
            `TyperAssigner#avoid`. However, if the expected type is fully defined and not
            a supertype of the widened type, we ascribe with the expected type instead.

            There's a special case having to do with anonymous classes. Sometimes the
            expected type of a block is the anonymous class defined inside it. In that
            case there's technically a leak which is not removed by the ascription.
        """
        def ascribeType(tree: Tree, pt: Type): Tree =
            match tree:
            case Block(stats, expr) as block if not expr.isInstanceOf[Closure]:
                expr1 = ascribeType(expr, pt)
                cpy.Block(block)(stats, expr1).withType(expr1.tpe)  # no assignType here because avoid is redundant
            case _:
                target = pt.simplified
                targetTpt = TypeTree(target, inferred = True)
                if tree.tpe <:< target: Typed(tree, targetTpt)
                else:
                    # This case should not normally arise. It currently does arise in test cases
                    # pos/t4080b.scala and pos/i7067.scala. In that case, a type ascription is wrong
                    # and would not pass Ycheck. We have to use a cast instead. TODO: follow-up why
                    # the cases arise and eliminate them, if possible.
                    tree.cast(targetTpt)

        def noLeaks(t: Tree): Boolean = escapingRefs(t, localSyms).isEmpty
        if (noLeaks(tree)): tree
        else:
            fullyDefinedType(tree.tpe, "block", tree.srcPos)
            var avoidingType := TypeOps.avoid(tree.tpe, localSyms)
            ptDefined = isFullyDefined(pt, ForceDegree.none)
            if (ptDefined and not (avoidingType.widenExpr <:< pt)): avoidingType := pt
            tree1 = ascribeType(tree, avoidingType)
            # `ptDefined` needed because of special case of anonymous classes
            assert(
                ptDefined or noLeaks(tree1) or tree1.tpe.isErroneous,
                i"leak: {escapingRefs(tree1, localSyms).toList}%, % in {tree1}"
            )
            tree1

    open def typedIf(tree: untpd.If, pt: Type)(using Context): Tree =
        if tree.isInline: checkInInlineContext("inline if", tree.srcPos)
        cond1 = typed(tree.cond, defn.BooleanType)

        def isIncomplete(tree: untpd.If): Boolean =
            match tree.elsep:
            case EmptyTree: True
            case (elsep: untpd.If): isIncomplete(elsep)
            case _: False

        # Insert a GADT cast if the type of the branch does not conform
        #   to the type assigned to the whole if tree.
        # This happens when the computation of the type of the if tree
        #   uses GADT constraints. See #15646.
        def gadtAdaptBranch(tree: Tree, branchPt: Type): Tree =
            match TypeComparer.testSubType(tree.tpe.widenExpr, branchPt):
            case CompareResult.OKwithGADTUsed: insertGadtCast(tree, tree.tpe.widen, branchPt)
            case _: tree

        branchPt = if isIncomplete(tree): defn.UnitType else: pt.dropIfProto

        result =
            if tree.elsep.isEmpty:
                thenp0 = typed(tree.thenp, branchPt)(using cond1.nullableContextIf(True))
                elsep1 = tpd.unitLiteral.withSpan(tree.span.endPos)

                # Discard a `then` value that only *conforms* to `Unit` (e.g. a Java
                # `FlexibleType[Unit]`, as returned by `Map[K, Unit].put`) so the branch is
                # actually `Unit`. Otherwise `assignType(If)`'s lub (used when the tree is
                # unpickled or rebuilt) recomputes the `if` to `lub(FlexibleType[Unit], Unit) =
                # FlexibleType[Unit]` and disagrees with the `Unit` hardcoded here, breaking TASTY
                # pickling round-trips. (The previous `FlexibleType` representation hid this: being
                # a freshly-allocated proxy rather than a hash-consed `AppliedType`, it failed the
                # `eq` check in `TypedTreeCopier.If`, forcing that copier to recompute the `if` to
                # the same lub the unpickler uses.)
                thenp1 =
                    if FlexibleType.isInstance(thenp0.tpe.widenExpr):
                        tpd.Block(thenp0 :: Nil, tpd.unitLiteral.withSpan(tree.span.endPos))
                    else: thenp0

                cpy.If(tree)(cond1, thenp1, elsep1).withType(defn.UnitType)
            else:
                val thenp1 :: elsep1 :: Nil =
                    harmonic(harmonize, pt):
                        thenp0 = typed(tree.thenp, branchPt)(using cond1.nullableContextIf(True))
                        elsep0 = typed(tree.elsep, branchPt)(using cond1.nullableContextIf(False))
                        thenp0 :: elsep0 :: Nil
                    .runtimeChecked
                resType = thenp1.tpe | elsep1.tpe
                # Adapt each branch to ensure that their types conforms to the
                #   type assigned to the if tree by inserting GADT casts.
                val thenp2 :: elsep2 :: Nil =
                    ((thenp1 :: elsep1 :: Nil) `map` (t => gadtAdaptBranch(t, resType)): @unchecked)
                cpy.If(tree)(cond1, thenp2, elsep2).withType(resType)

        def thenPathInfo = cond1.notNullInfoIf(True).seq(result.thenp.notNullInfo)
        def elsePathInfo = cond1.notNullInfoIf(False).seq(result.elsep.notNullInfo)
        result.withNotNullInfo(thenPathInfo.alt(elsePathInfo))
    end typedIf

    private def decomposeProtoFunction(pt: Type, defaultArity: Int, pos: SrcPos)(using Context): (List[Type], untpd.Tree) =
        """ Decompose function prototype into a list of parameter prototypes and a result
            prototype tree, using WildcardTypes where a type is not known.
            Note: parameter prototypes may be TypeBounds.
            For the result type we do this even if the expected type is not fully
            defined, which is a bit of a hack. But it's needed to make the following work
            (see typers.scala and printers/PlainPrinter.scala for examples).

               def double(x: Char): String = s"$x$x"
               "abc".flatMap(double)
        """
        def typeTree(tp: Type) =
            match tp:
            case (_: WildcardType): new untpd.InferredTypeTree
            case _: untpd.InferredTypeTree(tp)

        def interpolateWildcards =
            new TypeMap:
                def apply(t: Type): Type =
                    match t:
                    case WildcardType(bounds: TypeBounds): newTypeVar(apply(bounds.orElse(TypeBounds.empty)).bounds)
                    case _: mapOver(t)

        pt1 = pt.strippedDealias.normalized
        if pt1 `ne` pt1.dropFunctionRefinement:
            match pt1.nonPrivateMember(nme.apply).info:
            case (mt: MethodType) if mt.isResultDependent and defn.isContextFunctionType(mt.resultType):
                report.error(
                    em"Implementation restriction: Expected result type {pt1}\n                |is a curried dependent context function type. Such types are not yet supported.",
                    pos
                )
            case _: ()
        match pt1:
        case (tp: TypeParamRef):
            decomposeProtoFunction(ctx.typerState.constraint.entry(tp).bounds.hi, defaultArity, pos)
        case _:
            match pt1.findFunctionType:
            case pt1 if defn.isNonRefinedFunction(pt1):
                # if expected parameter type(s) are wildcards, approximate from below.
                # if expected result type is a wildcard, approximate from above.
                # this can type the greatest set of admissible closures.

                (pt1.argInfos.init, typeTree(interpolateWildcards(pt1.argInfos.last.hiBound)))
            case RefinedType(parent, nme.apply, MethodTpe(_, formals, restpe) as mt) if defn.isNonRefinedFunction(parent) and formals.length == defaultArity:
                (formals, untpd.InLambdaTypeTree(isResult = True, (_, syms) => restpe.substParams(mt, syms.map(_.termRef))))
            case defn.PolyFunctionOf(MethodTpe(_, formals, restpe) as mt) if formals.length == defaultArity:
                (formals, untpd.InLambdaTypeTree(isResult = True, (_, syms) => restpe.substParams(mt, syms.map(_.termRef))))
            case SAMType(MethodTpe(_, formals, _) as mt, samParent):
                restpe =
                    match mt.resultType:
                    case (mt: MethodType): mt.toFunctionType(isJava = samParent.classSymbol.`is`(JavaDefined))
                    case tp: tp

                tree =
                    if (mt.isResultDependent):
                        if (formals.length != defaultArity): typeTree(WildcardType)
                        else:
                            untpd.InLambdaTypeTree(isResult = True, (_, syms) => restpe.substParams(mt, syms.map(_.termRef)))
                    else: typeTree(restpe)

                (formals, tree)
            case _: (List.tabulate(defaultArity)(alwaysWildcardType), untpd.TypeTree())

    open def inferredFromTarget(param: untpd.ValDef, formal: Type, calleeType: Type, isErased: Boolean, paramIndex: Name => Int)(using Context): Type =
        """ The parameter type for a parameter in a lambda that does
            not have an explicit type given, and where the type is not known from the context.
            In this case the parameter type needs to be inferred the "target type" T known
            from the callee `f` if the lambda is of a form like `x => f(x)`.
            If `T` exists, we know that `S <: I <: T`.

            The inference makes two attempts:

              1. Compute the target type `T` and make it known that `S <: T`.
                 If the expected type `S` can be fully defined under ForceDegree.flipBottom,
                 pick this one (this might use the fact that S <: T for an upper approximation).
              2. Otherwise, if the target type `T` can be fully defined under ForceDegree.flipBottom,
                 pick this one.

            If both attempts fail, return `NoType`.
        """
        target =
            match calleeType.widen:
            case (mtpe: MethodType):
                pos = paramIndex(param.name)
                if pos < mtpe.paramInfos.length:
                    tp = mtpe.paramInfos(pos)
                    # This works only if vararg annotations match up.
                    # See neg/i14367.scala for an example where the inferred type is mispredicted.
                    # Nevertheless, the alternative would be to give up completely, so this is
                    # defensible.
                    # Strip inferred erased annotation, to avoid accidentally inferring erasedness
                    if not isErased: tp.stripAnnots(_.symbol != defn.ErasedParamAnnot) else: tp
                else: NoType
            case _: NoType

        if target.exists: formal <:< target
        if not formal.isExactlyNothing and isFullyDefined(formal, ForceDegree.flipBottom): formal
        else if target.exists and isFullyDefined(target, ForceDegree.flipBottom): target
        else: NoType

    open def typedFunction(tree: untpd.Function, pt: Type)(using Context): Tree =
        if (ctx.mode `is` Mode.Type): typedFunctionType(tree, pt) else: typedFunctionValue(tree, pt)

    open def typedFunctionType(tree: untpd.Function, pt: Type)(using Context): Tree =
        val untpd.Function(args, result) = tree
        match result:
        case untpd.CapturesAndResult(refs, result1):
            return:
                typedUnadapted(untpd.makeRetaining(cpy.Function(tree)(args, result1), refs, tpnme.retains), pt)
        case _: ()

        var funFlags :=
            match tree:
            case (tree: untpd.FunctionWithMods): tree.mods.flags
            case _: EmptyFlags

        numArgs = args.length
        isContextual = funFlags.`is`(Given)
        isImpure = funFlags.`is`(Impure)

        def typedDependent(params: List[untpd.ValDef], result: untpd.Tree)(using Context): Tree =
            """ Typechecks dependent function type with given parameters `params`"""
            params1 = if funFlags.`is`(Given): params.map(_.withAddedFlags(Given)) else: params
            appDef0 = untpd.DefDef(nme.apply, List(params1), result, EmptyTree).withSpan(tree.span)
            index(appDef0 :: Nil)
            appDef = typed(appDef0).asInstanceOf[DefDef]
            mt = appDef.symbol.info.asInstanceOf[MethodType]
            if (mt.isParamDependent):
                report.error(
                    em"{mt} is an illegal function type because it has inter-parameter dependencies",
                    tree.srcPos
                )
            # Restart typechecking if there are erased classes that we want to mark erased
            if mt.paramErasureStatuses.lazyZip(mt.paramInfos).exists((paramErased, info) => not paramErased and info.derivesFrom(defn.ErasedClass)):
                newParams =
                    params1.zipWithConserve(mt.paramInfos): (param, info) =>
                        if info.derivesFrom(defn.ErasedClass): param.withAddedFlags(Erased) else: param

                typedDependent(newParams, result)
            else:
                core =
                    if mt.hasErasedParams: TypeTree(defn.PolyFunctionClass.typeRef)
                    else:
                        resTpt = TypeTree(mt.nonDependentResultApprox).withSpan(result.span)
                        paramTpts = appDef.termParamss.head.map(p => TypeTree(p.tpt.tpe).withSpan(p.tpt.span))
                        funSym = defn.FunctionSymbol(numArgs, isContextual)
                        tycon = TypeTree(funSym.typeRef)
                        AppliedTypeTree(tycon, paramTpts :+ resTpt)

                res = RefinedTypeTree(core, List(appDef), ctx.owner.asClass)
                if isImpure: typed(untpd.makeRetaining(untpd.TypedSplice(res), Nil, tpnme.retainsCap), pt) else: res
        end typedDependent

        match args:
        case ValDef(_, _, _) :: _:
            fixThis =
                new untpd.UntypedTreeMap:
                    # pretype all references of this so that they do not refer to the
                    # refined type being constructed
                    override def transform(tree: untpd.Tree)(using Context): untpd.Tree =
                        match tree:
                        case This(id): untpd.TypedSplice(typedExpr(tree))
                        case _: super.transform(tree)

            val untpd.Function(fixedArgs: List[untpd.ValDef] @unchecked, fixedResult) =
                (fixThis.transform(tree): @unchecked)
            typedDependent(fixedArgs, fixedResult)(using ctx.fresh.setOwner(newRefinedClassSymbol(tree.span)).setNewScope)
        case _:
            funSym = defn.FunctionSymbol(numArgs, isContextual, isImpure)
            funTpt = typed(cpy.AppliedTypeTree(tree)(untpd.TypeTree(funSym.typeRef), args :+ result), pt)
            # if there are any erased classes, we need to re-do the typecheck.
            match funTpt:
            case (r: AppliedTypeTree) if r.args.init.exists(_.tpe.derivesFrom(defn.ErasedClass)):
                typedFunctionType(desugar.makeFunctionWithValDefs(tree), pt)
            case _: funTpt

    open def typedFunctionValue(tree: untpd.Function, pt: Type)(using Context): Tree =
        val untpd.Function(params: List[untpd.ValDef] @unchecked, _) = (tree: @unchecked)

        isContextual =
            match tree:
            case (tree: untpd.FunctionWithMods): tree.mods.`is`(Given)
            case _: False

        var fnBody := tree.body
        """ The function body to be returned in the closure. Can become a TypedSplice
            of a typed expression if this is necessary to infer a parameter type.
        """

        def paramIndices(param: untpd.ValDef, args: List[untpd.Tree]): List[Int] =
            """ If parameter `param` appears exactly once as an argument in `args`,
                the singleton list consisting of its position in `args`, otherwise `Nil`.
            """
            def loop(args: List[untpd.Tree], start: Int): List[Int] =
                match args:
                case arg :: args1:
                    others = loop(args1, start + 1)
                    if (untpd.refersTo(arg, param)): start :: others else: others
                case _: Nil

            allIndices = loop(args, 0)
            if (allIndices.length == 1): allIndices else: Nil

        var paramIndex := Map[Name, Int]()
        """ A map from parameter names to unique positions where the parameter
            appears in the argument list of an application.
        """

        def containsParamRef(tree: untpd.Tree, params: List[untpd.ValDef]): Boolean =
            from .untpd import *

            acc =
                new UntypedTreeAccumulator[Boolean]:
                    def apply(x: Boolean, t: Tree)(using Context) =
                        if x: True
                        else:
                            match t:
                            case (_: untpd.TypedSplice): False
                            case Ident(name): params.exists(_.name == name)
                            case _: foldOver(x, t)

            acc(False, tree)

        lazy val calleeType: Type =
            """ Infer parameter type from the body of the function

                1. If function is of the form

                    (x1, ..., xN) => f(... x1, ..., XN, ...)

                where each `xi` occurs exactly once in the argument list of `f` (in
                any order), the type of `f`, otherwise NoType.

                2. If the function is of the form

                   (using x1, ..., xN) => f

                where `f` is a contextual function type of the form `(T1, ..., TN) ?=> T`,
                then `xi` takes the type `Ti`.

                Updates `fnBody` and `paramIndex` as a side effect.
                @post: If result exists, `paramIndex` is defined for the name of
                       every parameter in `params`.
            """
            match untpd.stripAnnotated(untpd.unsplice(fnBody)):
            case (ident: untpd.Ident) if isContextual:
                ident1 = typedIdent(ident, WildcardType)
                tp = ident1.tpe.widen
                if defn.isContextFunctionType(tp) and params.size == defn.functionArity(tp):
                    paramIndex := params.map(_.name).zipWithIndex.toMap
                    fnBody := untpd.TypedSplice(ident1)
                    tp.select(nme.apply)
                else: NoType
            case Apply(expr, args) as app:
                paramIndex := [(param.name, idx) for param in params for idx in paramIndices(param, args)].toMap
                if (paramIndex.size == params.length):
                    match expr:
                    case untpd.TypedSplice(expr1): expr1.tpe
                    case _ if not containsParamRef(expr, params):
                        outerCtx = ctx
                        nestedCtx = outerCtx.fresh.setNewTyperState()
                        inContext(nestedCtx):
                            # try to type expr with fresh unknown arguments.
                            protoArgs = args.map(arg => untpd.Ident(UniqueName.fresh()).withSpan(arg.span))
                            callProto = FunProto(protoArgs, WildcardType)(self, app.applyKind)
                            expr1 = typedExpr(expr, callProto)
                            if nestedCtx.reporter.hasErrors: NoType
                            else:
                                inContext(outerCtx):
                                    nestedCtx.typerState.commit()
                                    fnBody := cpy.Apply(fnBody)(untpd.TypedSplice(expr1), args)
                                    expr1.tpe
                    case _: NoType
                else: NoType
            case _: NoType

        def instantiatableTypeVar(tp: Type): Type =
            """ Find one instantiatable type variable bounded by function types that appear
                deeply inside `tp`, including union or intersection types.
            """
            match tp.dealias:
            case (tp: AndOrType):
                t1 = instantiatableTypeVar(tp.tp1)
                if t1.exists: t1 else: instantiatableTypeVar(tp.tp2)
            case FlexibleType(hi): instantiatableTypeVar(hi)
            case (tp: TypeVar) if isConstrainedByFunctionType(tp):
                # Only instantiate if the type variable is constrained by function types
                tp
            case _: NoType

        def isConstrainedByFunctionType(tvar: TypeVar): Boolean =
            origin = tvar.origin
            bounds = ctx.typerState.constraint.bounds(origin)

            # The search is done by the best-effort, and we don't look into TypeVars recursively.
            def containsFunctionType(tp: Type): Boolean =
                match tp.dealias:
                case tp if defn.isFunctionType(tp): True
                case SAMType(_, _): True
                case (tp: AndOrType): containsFunctionType(tp.tp1) or containsFunctionType(tp.tp2)
                case _: False

            containsFunctionType(bounds.lo) or containsFunctionType(bounds.hi)

        if untpd.isFunctionWithUnknownParamType(tree):
            # Try to instantiate `pt` when possible.
            # * If `pt` is a type variable, we try to instantiate it directly.
            # * If `pt` is a more complex type, we try to instantiate it deeply by searching
            #   a nested type variable bounded by a function type to help infer parameter types.
            # If it does not work the error will be reported later in `inferredParam`,
            # when we try to infer the parameter type.
            # Note: we only check the `calleeType` if there is a TypeVar to instantiate to
            # prioritize inferring from the callee.
            tp = if pt.isInstanceOf[TypeVar]: pt else: instantiatableTypeVar(pt)
            if tp.exists and not calleeType.exists: isFullyDefined(tp, ForceDegree.flipBottom)
        val (protoFormals, resultTpt) = decomposeProtoFunction(pt, params.length, tree.srcPos)

        def protoFormal(i: Int): Type =
            if (protoFormals.length == params.length): protoFormals(i)
            else: errorType(WrongNumberOfParameters(tree, params.length, pt, protoFormals.length), tree.srcPos)

        var desugared: untpd.Tree := EmptyTree
        if protoFormals.length == 1 and params.length != 1:
            firstFormal = protoFormals.head.loBound
            if ptIsCorrectProduct(firstFormal, params):
                isGenericTuple =
                    firstFormal.isNamedTupleType
                    or (firstFormal.derivesFrom(defn.TupleClass) and not defn.isTupleClass(firstFormal.typeSymbol))

                desugared := desugar.makeTupledFunction(params, fnBody, isGenericTuple)
        else if protoFormals.length > 1 and params.length == 1:
            def isParamRef(scrut: untpd.Tree): Boolean =
                match scrut:
                case untpd.Annotated(scrut1, _): isParamRef(scrut1)
                case untpd.Ident(id): id == params.head.name

            match fnBody:
            case untpd.Match(scrut, untpd.CaseDef(untpd.Tuple(elems), untpd.EmptyTree, rhs) :: Nil as cases) if scrut.span.isSynthetic and isParamRef(scrut) and elems.hasSameLengthAs(protoFormals):
                # If `pt` is N-ary function type, convert synthetic lambda
                #   x$1 => x$1 match case (a1, ..., aN) => e
                # to
                #   (a1, ..., aN) => e
                params1 = desugar.patternsToParams(elems)

                matchCheck =
                    scrut.getAttachment(desugar.CheckIrrefutable).getOrElse(desugar.MatchCheck.IrrefutablePatDef)

                desugared :=
                    if params1.hasSameLengthAs(elems): cpy.Function(tree)(params1, rhs)
                    else: desugar.makeCaseLambda(cases, matchCheck, protoFormals.length)
            case _: ()
        if desugared.isEmpty:
            forceDegree =
                if pt.isValueType:
                    # Allow variables that appear invariantly in `pt` to be improved by mapping
                    # bottom types in their instance types to fresh type variables
                    new ForceDegree.Value(IfBottom.fail):
                        val tvmap = variances(pt)
                        override def canImprove(tvar: TypeVar) = tvmap.computedVariance(tvar) == (0: Integer)
                else: ForceDegree.failBottom

            val inferredParams: List[untpd.ValDef] =
                params.zipWithIndex.traverse:
                    case (param, i):
                        yield:
                            if (not param.tpt.isEmpty): param
                            else:
                                formalBounds = protoFormal(i)
                                formal = formalBounds.loBound
                                isBottomFromWildcard = (formalBounds `ne` formal) and formal.isExactlyNothing
                                knownFormal = isFullyDefined(formal, forceDegree)

                                # If the expected formal is a TypeBounds wildcard argument with Nothing as lower bound,
                                # try to prioritize inferring from target. See issue 16405 (tests/run/16405.scala)
                                paramType =
                                    # Strip inferred erased annotation, to avoid accidentally inferring erasedness
                                    normalizedFormal =
                                        if not param.mods.`is`(Erased): formal.stripAnnots(_.symbol != defn.ErasedParamAnnot) else: formal

                                    if knownFormal and not isBottomFromWildcard: normalizedFormal
                                    else:
                                        inferredFromTarget(param, normalizedFormal, calleeType, param.mods.`is`(Erased), paramIndex).orElse:
                                            if knownFormal: normalizedFormal
                                            else:
                                                errorType(
                                                    AnonymousFunctionMissingParamType(param, tree, inferredType = formal, expectedType = pt),
                                                    param.srcPos
                                                )

                                untpdTpt =
                                    match formal:
                                    case (_: WildcardType):
                                        # In this case we have a situation like f(_), where we expand in the end to
                                        # (x: T) => f(x) and `T` is taken from `f`'s declared parameters. In this case
                                        # we treat the type as declared instead of inferred. InferredType is used for
                                        # types that are inferred from the context.
                                        untpd.TypeTree()
                                    case _: InferredTypeTree()

                                paramTpt =
                                    untpd.TypedSplice:
                                        untpdTpt.withType(paramType.translateFromRepeated(toArray = False)).withSpan(param.span.endPos)

                                cpy.ValDef(param)(tpt = paramTpt).withAddedFlags(param.mods.flags & Erased)

            desugared := desugar.makeClosure(inferredParams, fnBody, resultTpt, tree.span)
        typed(desugared, pt).showing(i"desugared fun {tree} --> {desugared} with pt = {pt}", typr)

    open def typedPolyFunction(tree: untpd.PolyFunction, pt: Type)(using Context): Tree =
        tree1 = desugar.normalizePolyFunction(tree)
        if (ctx.mode `is` Mode.Type): typed(desugar.makePolyFunctionType(tree1), pt)
        else: typedPolyFunctionValue(desugar.elimContextBounds(tree1).asInstanceOf[untpd.PolyFunction], pt)

    open def typedPolyFunctionValue(tree: untpd.PolyFunction, pt: Type)(using Context): Tree =
        """ Type a polymorphic function literal `[tparams] => body` by expanding it to a
            closure over a polymorphic method without term parameters:
            ```
               def $anonfun[tparams]: R = body
               Closure($anonfun)
            ```
            The result type `R` is inferred from the expected type if that is a polymorphic
            function type `[T_1, ..., T_M] => R` with the same number of type parameters.
        """
        val untpd.PolyFunction(tparams: List[untpd.TypeDef] @unchecked, fun) = (tree: @unchecked)
        dpt = pt.dealias

        resultTpt =
            match dpt:
            case defn.PolyFunctionOf(poly: PolyType) if tparams.lengthCompare(poly.paramNames) == 0:
                # If the expected type is a polymorphic function with the same number of
                # type parameters, infer the result type from the expected type.
                untpd.InLambdaTypeTree(
                    isResult = True,
                    (tsyms, _) => poly.resultType.substParams(poly, tsyms.map(_.typeRef))
                )
            case _: untpd.TypeTree()

        typed(desugar.makeClosure(tparams, fun, resultTpt, tree.span), pt)

    open def typedClosure(tree: untpd.Closure, pt: Type)(using Context): Tree =
        env1 = tree.env.mapconserve(typed(_))
        meth1 = typedUnadapted(tree.meth)

        target =
            if (tree.tpt.isEmpty):
                match meth1.tpe.widen:
                case (mt: MethodType):
                    match pt.findFunctionType:
                    case SAMType(samMeth, samParent) if not ctx.erasedTypes and not defn.isFunctionNType(samParent) and mt <:< samMeth and not mt.isImplicitMethod:
                        if defn.isContextFunctionType(mt.resultType):
                            report.error(
                                em"Implementation restriction: cannot convert this expression to `{samParent}`\n                        |because its result type `{mt.resultType}` is a contextual function type.",
                                tree.srcPos
                            )

                        targetTpe =
                            if isFullyDefined(samParent, ForceDegree.all): samParent
                            else if samParent.isRef(defn.PartialFunctionClass):
                                # Replace the underspecified expected type by one based on the closure method type
                                defn.PartialFunctionOf(mt.firstParamTypes.head, mt.resultType)
                            else: errorType(em"result type of lambda is an underspecified SAM type {samParent}", tree.srcPos)

                        TypeTree(targetTpe)
                    case _:
                        if (mt.isParamDependent): errorTree(tree, ClosureCannotHaveInternalParameterDependencies(mt))
                        else if hasCaptureConversionArg(mt.resType):
                            errorTree(
                                tree,
                                em"cannot turn method type {mt} into closure\n                        |because it has capture conversion skolem types"
                            )
                        else: EmptyTree
                case PolyType(_, mt: MethodType) as poly:
                    if (mt.isParamDependent): errorTree(tree, ClosureCannotHaveInternalParameterDependencies(poly))
                    else:
                        # Polymorphic SAMs are not currently supported (#6904).
                        EmptyTree
                case (poly: PolyType):
                    # Polymorphic function without term parameters: `[T] => R`
                    EmptyTree
                case tp: TypeTree(defn.AnyType)
            else: typed(tree.tpt)

        #println(i"typing closure $tree : ${meth1.tpe.widen}")
        assignType(cpy.Closure(tree)(env1, meth1, target), meth1, target)

    open def typedMatch(tree: untpd.Match, pt: Type)(using Context): Tree =
        match tree.selector:
        case EmptyTree:
            if (tree.isInline):
                checkInInlineContext("summonFrom", tree.srcPos)

                cases1 =
                    tree.cases.mapconserve:
                        case CaseDef(Typed(Ident(nme.WILDCARD), _) as pat, _, _) as cdef:
                            # case _ : T  -->  case _$n : T
                            cpy.CaseDef(cdef)(pat = untpd.Bind(WildcardParamName.fresh(), pat))
                        case cdef: cdef

                typedMatchFinish(tree, tpd.EmptyTree, defn.ImplicitScrutineeTypeRef, cases1, pt)
            else:
                val (protoFormals, _) = decomposeProtoFunction(pt, 1, tree.srcPos)
                checkMode = desugar.MatchCheck.Exhaustive
                typed(desugar.makeCaseLambda(tree.cases, checkMode, protoFormals.length).withSpan(tree.span), pt)
        case _:
            if tree.isInline: checkInInlineContext("inline match", tree.srcPos)
            sel1 = typedExpr(tree.selector)
            rawSelectorTpe = fullyDefinedType(sel1.tpe, "pattern selector", tree.srcPos)

            selType =
                match rawSelectorTpe:
                case (c: ConstantType): c
                case otherTpe: otherTpe.widen

            def isMatchTypeShaped(mt: MatchType): Boolean =
                """ Does `tree` has the same shape as the given match type?
                    We only support typed patterns with empty guards, but
                    that could potentially be extended in the future.
                """
                mt.cases.size == tree.cases.size and sel1.tpe.frozen_<:<(mt.scrutinee) and tree.cases.forall(_.guard.isEmpty) and tree.cases.map(cas => untpd.unbind(untpd.unsplice(cas.pat))).zip(mt.cases).forall:
                    case (pat: untpd.Typed, pt):
                        # To check that pattern types correspond we need to type
                        # check `pat` here and throw away the result.
                        val gadtCtx: Context = ctx.fresh.setFreshGADTBounds
                        pat1 = typedPattern(pat, selType)(using gadtCtx)

                        tpt =
                            match tpd.unbind(tpd.unsplice(pat1)):
                            case Typed(_, tpt): tpt
                            case UnApply(fun, _, p1 :: _) if fun.symbol == defn.TypeTest_unapply: p1

                        match instantiateMatchTypeProto(pat1, pt):
                        case defn.MatchCase(patternTp, _): tpt.tpe `frozen_=:=` patternTp
                        case _: False
                    case (Ident(nme.WILDCARD) as id, pt):
                        match pt:
                        case defn.MatchCase(patternTp, _): defn.AnyType `frozen_=:=` patternTp
                        case _: False
                    case _: False

            result =
                match pt.underlyingNormalizable:
                case (mt: MatchType) if isMatchTypeShaped(mt):
                    typedDependentMatchFinish(tree, sel1, selType, tree.cases, mt)
                case _: typedMatchFinish(tree, sel1, selType, tree.cases, pt)

            def runtimeCheckedBrackets(sel: untpd.Tree): Option[(String, String)] =
                """ Are some form of brackets necessary to annotate the tree `sel` as `.runtimeChecked`?
                    If so, return a Some(opening bracket, closing bracket), otherwise None.
                """
                match sel:
                case (_: untpd.If) | (_: untpd.Match) | (_: untpd.ForYield) | (_: untpd.ParsedTry) | (_: untpd.Try) | (_: untpd.Typed):
                    Some("(", ")")
                case (_: untpd.Block): Some("{", "}")
                case _: `None`

            match result:
            case Match(sel, CaseDef(pat, _, _) :: _) as result:
                match tree.selector.removeAttachment(desugar.CheckIrrefutable):
                case Some(checkMode) if not (sel.tpe.hasAnnotation(defn.UncheckedAnnot) or sel.tpe.hasAnnotation(defn.RuntimeCheckedAnnot)):
                    isPatDef = checkMode == desugar.MatchCheck.IrrefutablePatDef
                    if not checkIrrefutable(sel, pat, isPatDef) and sourceVersion.isAtLeast(`3.2`) and sourceVersion.isMigrating:
                        if isPatDef:
                            patchText = if sourceVersion.isAtLeast(`3.8`): ".runtimeChecked" else: ": @unchecked"
                            match runtimeCheckedBrackets(tree.selector):
                            case `None`: patch(Span(tree.selector.span.end), patchText)
                            case Some(bl, br):
                                patch(Span(tree.selector.span.start), s"{bl}")
                                patch(Span(tree.selector.span.end), s"{br}{patchText}")
                        else: patch(Span(tree.span.start), "case ")

                    # skip exhaustivity check in later phase
                    # TODO: move the check above to patternMatcher phase
                    runtimeCheckedTpe =
                        AnnotatedType(sel.tpe.widen, Annotation(defn.RuntimeCheckedAnnot, tree.selector.span))

                    tpd.cpy.Match(result)(
                        selector = tpd.Typed(sel, tpd.TypeTree(runtimeCheckedTpe, inferred = True)),
                        cases = result.cases
                    )
                case _: result
            case _: result

    open def typedDependentMatchFinish(tree: untpd.Match, sel: Tree, wideSelType0: Type, cases: List[untpd.CaseDef], pt: MatchType)(using Context): Tree =
        """ Special typing of Match tree when the expected type is a MatchType,
            and the patterns of the Match tree and the MatchType correspond.
        """
        var caseCtx := ctx
        var wideSelType := wideSelType0
        var alreadyStripped := False

        cases1 =
            tree.cases.zip(pt.cases).map:
                case (cas, tpe):
                    witness val given_Context: Context = caseCtx
                    case1 = typedCase(cas, sel, wideSelType, tpe)
                    caseCtx := Nullables.afterPatternContext(sel, case1.pat)
                    if ctx.explicitNulls and not alreadyStripped and Nullables.matchesNull(case1):
                        wideSelType := wideSelType.stripNull()
                        alreadyStripped := True
                    case1
            .asInstanceOf[List[CaseDef]]

        assignType(cpy.Match(tree)(sel, cases1), sel, cases1).cast(pt).withNotNullInfo:
            notNullInfoFromCases(sel.notNullInfo, cases1)

    # Overridden in InlineTyper for inline matches
    open def typedMatchFinish(tree: untpd.Match, sel: Tree, wideSelType: Type, cases: List[untpd.CaseDef], pt: Type)(using Context): Tree =
        cases1 =
            harmonic(harmonize, pt)(typedCases(cases, sel, wideSelType, pt.dropIfProto)).asInstanceOf[List[CaseDef]]

        assignType(cpy.Match(tree)(sel, cases1), sel, cases1).withNotNullInfo:
            notNullInfoFromCases(sel.notNullInfo, cases1)

    private def notNullInfoFromCases(initInfo: NotNullInfo, cases: List[CaseDef])(using Context): NotNullInfo =
        if cases.isEmpty:
            # Empty cases is not allowed for match tree in the source code,
            # but it can be generated by inlining: `tests/pos/i19198.scala`.
            initInfo
        else: cases.map(_.notNullInfo).reduce(_.alt(_))

    open def typedCases(cases: List[untpd.CaseDef], sel: Tree, wideSelType0: Type, pt: Type)(using Context): List[CaseDef] =
        var caseCtx := ctx
        var wideSelType := wideSelType0
        var alreadyStripped := False
        cases.mapconserve: cas =>
            witness val given_Context: Context = caseCtx
            case1 = typedCase(cas, sel, wideSelType, pt)
            caseCtx := Nullables.afterPatternContext(sel, case1.pat)
            if ctx.explicitNulls and not alreadyStripped and Nullables.matchesNull(case1):
                wideSelType := wideSelType.stripNull()
                alreadyStripped := True
            case1

    private def indexPattern(cdef: untpd.CaseDef)(using Context) =
        """ - strip all instantiated TypeVars from pattern types.
              run/reducable.scala is a test case that shows stripping typevars is necessary.
            - enter all symbols introduced by a Bind in current scope
        """
        new TreeMap:
            val stripTypeVars =
                new TypeMap:
                    def apply(t: Type) = mapOver(t)

            override def transform(trt: Tree)(using Context) =
                match super.transform(trt.withType(stripTypeVars(trt.tpe))):
                case (b: Bind):
                    sym = b.symbol
                    assert(sym.name != tpnme.WILDCARD)
                    if ctx.scope.lookup(b.name) == NoSymbol: ctx.enter(sym)
                    else: report.error(new DuplicateBind(b, cdef), b.srcPos)
                    if (not ctx.isAfterTyper):
                        bounds = ctx.gadt.fullBounds(sym)
                        if (bounds != None): sym.info := bounds
                    b
                case t: t

    open def instantiateMatchTypeProto(pat: Tree, pt: Type)(using Context) =
        """ If the prototype `pt` is the type lambda (when doing a dependent
            typing of a match), instantiate that type lambda with the pattern
            variables found in the pattern `pat`.
        """
        match pt:
        case (caseTp: HKTypeLambda):
            bindingsSyms = tpd.patVars(pat).reverse

            bindingsTps =
                bindingsSyms.collect:
                    case sym if sym.isType: sym.typeRef

            caseTp.appliedTo(bindingsTps)
        case pt: pt

    open def caseRest(cdef: untpd.CaseDef, pat: Tree, pt: Type, originalCtx: Context)(using Context) =
        pt1 =
            match instantiateMatchTypeProto(pat, pt):
            case defn.MatchCase(_, bodyPt): bodyPt
            case pt: pt

        pat1 = indexPattern(cdef).transform(pat)
        guard1 = typedExpr(cdef.guard, defn.BooleanType)

        var body1 :=
            ensureNoLocalRefs(
                typedExpr(cdef.body, pt1)(using ctx.addNotNullInfo(guard1.notNullInfoIf(True))),
                pt1,
                ctx.scope.toList
            )

        if ctx.gadt.isNarrowing:
            # Store GADT constraint for retrieval in PostTyper and PatternMatcher.
            # GADT constraints are necessary to correctly check bounds of type app,
            # see tests/pos/i12226 and issue #12226. It might be possible that this
            # will end up taking too much memory. If it does, we should just limit
            # how much GADT constraints we infer - it's always sound to infer less.
            pat1.putAttachment(InferredGadtConstraints, ctx.gadt)
        if pt1.isValueType: #[ insert a cast if body does not conform to expected type if we disregard gadt bounds ]# body1 := body1.ensureConforms(pt1)(using originalCtx)
        nni = pat1.notNullInfo.seq(guard1.notNullInfoIf(True)).seq(body1.notNullInfo)
        assignType(cpy.CaseDef(cdef)(pat1, guard1, body1), pat1, body1).withNotNullInfo(nni)

    open def typedCase(tree: untpd.CaseDef, sel: Tree, wideSelType: Type, pt: Type)(using Context): CaseDef =
        """ Type a case."""
        originalCtx = ctx
        val gadtCtx: Context = ctx.fresh.setFreshGADTBounds
        pat1 = typedPattern(tree.pat, wideSelType)(using gadtCtx)
        caseRest(tree, pat1, pt, originalCtx)(using Nullables.caseContext(sel, pat1)(using gadtCtx.fresh.setNewScope))

    open def typedLabeled(tree: untpd.Labeled)(using Context): Labeled =
        bind1 = typedBind(tree.bind, WildcardType).asInstanceOf[Bind]
        expr1 = typed(tree.expr, bind1.symbol.info)
        assignType(cpy.Labeled(tree)(bind1, expr1)).withNotNullInfo(expr1.notNullInfo.retractedInfo)

    open def typedTypeCase(cdef: untpd.CaseDef, selType: Type, pt: Type)(using Context): CaseDef =
        """ Type a case of a type match"""
        def caseRest(using Context) =
            pat1 = withMode(Mode.Pattern)(checkSimpleKinded(typedType(cdef.pat, mapPatternBounds = True)))
            if not ctx.isAfterTyper and pt != defn.ImplicitScrutineeTypeRef:
                withMode(Mode.GadtConstraintInference)(TypeComparer.constrainPatternType(pat1.tpe, selType))
            pat2 = indexPattern(cdef).transform(pat1)
            var body1 := typedType(cdef.body, pt)
            if not body1.isType:
                assert(ctx.reporter.errorsReported)
                body1 := TypeTree(errorType(em"<error: not a type>", cdef.srcPos))
            assignType(cpy.CaseDef(cdef)(pat2, EmptyTree, body1), pat2, body1)

        caseRest(using ctx.fresh.setFreshGADTBounds.setNewScope)

    open def typedReturn(tree: untpd.Return)(using Context): Return =
        def enclMethInfo(cx: Context): (Tree, Type) =
            owner = cx.owner
            if owner.isType:
                report.error(ReturnOutsideMethodDefinition(owner), tree.srcPos)
                (EmptyTree, WildcardType)
            else if owner != cx.outer.owner and owner.isRealMethod:
                if owner.isInlineMethod: (EmptyTree, errorType(NoReturnFromInlineable(owner), tree.srcPos))
                else if not owner.isCompleted:
                    (EmptyTree, errorType(MissingReturnTypeWithReturnStatement(owner), tree.srcPos))
                else: (Ident(TermRef(NoPrefix, owner.asTerm)), owner.returnProto)
            else: enclMethInfo(cx.outer)

        val (_ as `from`, proto) =
            if tree.`from`.isEmpty: enclMethInfo(ctx)
            else:
                val `from` = tree.`from`.asInstanceOf[tpd.Tree]
                proto = if (ctx.erasedTypes): `from`.symbol.info.finalResultType else: WildcardType  # We cannot reliably detect the internal type view of polymorphic or dependent methods
                # because we do not know the internal type params and method params.
                # Hence no adaptation is possible, and we assume WildcardType as prototype.
                (`from`, proto)
        expr1 = typedExpr(tree.expr `orElse` untpd.syntheticUnitLiteral.withSpan(tree.span), proto)
        assignType(cpy.Return(tree)(expr1, `from`)).withNotNullInfo(expr1.notNullInfo.terminatedInfo)
    end typedReturn

    open def typedWhileDo(tree: untpd.WhileDo)(using Context): Tree =
        inContext(Nullables.whileContext(tree.span)):
            cond1 = if (tree.cond `eq` EmptyTree): EmptyTree else: typed(tree.cond, defn.BooleanType)
            body1 = typed(tree.body, defn.UnitType)(using cond1.nullableContextIf(True))
            assignType(cpy.WhileDo(tree)(cond1, body1)).withNotNullInfo:
                body1.notNullInfo.retractedInfo.seq(cond1.notNullInfoIf(False))

    open def addCanThrowCapabilities(expr: untpd.Tree, cases: List[CaseDef])(using Context): untpd.Tree =
        """ Add givens reflecting `CanThrow` capabilities for all checked exceptions matched
            by `cases`. The givens appear in nested blocks with earlier cases leading to
            more deeply nested givens. This way, given priority will be the same as pattern priority.
            The functionality is enabled if the experimental.saferExceptions language feature is enabled.
        """
        def makeCanThrow(tp: Type): untpd.Tree =
            untpd.ValDef(CanThrowEvidenceName.fresh(), untpd.TypeTree(defn.CanThrowClass.typeRef.appliedTo(tp)), untpd.ref(defn.Caps_erasedValue)).withFlags(Given | Final | Erased).withSpan:
                expr.span

        caughtExceptions =
            if Feature.enabled(Feature.saferExceptions):
                cases.traverse:
                    case CaseDef(pat, guard, _):
                        if pat.tpe.widen.isCheckedException:
                            yield:
                                checkCatch(pat, guard)
                                pat.tpe.widen
            else: Seq.empty

        if caughtExceptions.isEmpty: expr
        else:
            capabilityProof = caughtExceptions.reduce(OrType(_, _, True))
            untpd.Block(makeCanThrow(capabilityProof), expr)

    open def typedTry(tree: untpd.Try, pt: Type)(using Context): Try =
        """ Graphic explanation of NotNullInfo logic:
            Leftward exit indicates exceptional case
            Downward exit indicates normal case

                     ┌─────┐
                     │ Try ├─────┬────────┬─────┐
                     └──┬──┘     ▼        ▼     │
                        │    ┌───────┐┌───────┐ │
                        │    │ Catch ││ Catch ├─┤
                        │    └───┬───┘└───┬───┘ │
                        └─┬──────┴────────┘     │
                          ▼                     ▼
                     ┌─────────┐           ┌─────────┐
                     │ Finally ├──────┐    │ Finally ├──┐
                     └────┬────┘      │    └────┬────┘  │
                          ▼           └─────────┴───────┴─►
            exprNNInfo = Effect of the try block if completed normally
            casesNNInfo = Effect of catch blocks completing normally
            normalAfterCasesInfo = Exceptional try followed by normal catches
            We type finalizer with normalAfterCasesInfo.retracted

            Overall effect of try-catch-finally =
            resNNInfo =
            (exprNNInfo OR normalAfterCasesInfo) followed by normal finally block

            For all nninfo, if a tree can be typed using nninfo.retractedInfo, then it can
            also be typed using nninfo.
        """
        val expr2 :: cases2x =
            harmonic(harmonize, pt):
                # We want to type check tree.expr first to comput NotNullInfo, but `addCanThrowCapabilities`
                # uses the types of patterns in `tree.cases` to determine the capabilities.
                # Hence, we create a copy of cases with empty body and type check that first, then type check
                # the rest of the tree in order.
                # It may seem that invalid references can be created if the type of the pattern contains
                # type binds, but this is not a valid `CanThrow` capability (checked by `addCanThrowCapabilities`),
                # so it is not a problem.
                casesEmptyBody1 = tree.cases.mapconserve(cpy.CaseDef(_)(body = EmptyTree))
                casesEmptyBody2 = typedCases(casesEmptyBody1, EmptyTree, defn.ThrowableType, WildcardType)
                expr1 = typed(addCanThrowCapabilities(tree.expr, casesEmptyBody2), pt.dropIfProto)
                casesCtx = ctx.addNotNullInfo(expr1.notNullInfo.retractedInfo)
                cases1 = typedCases(tree.cases, EmptyTree, defn.ThrowableType, pt.dropIfProto)(using casesCtx)
                expr1 :: cases1
            .runtimeChecked
        cases2 = cases2x.asInstanceOf[List[CaseDef]]
        exprNNInfo = expr2.notNullInfo
        casesNNInfo = cases2.map(_.notNullInfo).foldLeft(NotNullInfo.empty.terminatedInfo)(_.alt(_))
        normalAfterCasesInfo = exprNNInfo.retractedInfo.seq(casesNNInfo)

        # It is possible to have non-exhaustive cases, and some exceptions are thrown and not caught.
        # Therefore, the code in the finalizer and after the try block can only rely on the retracted
        # info from the cases' body.
        finalizer1 =
            typed(tree.finalizer, defn.UnitType)(using ctx.addNotNullInfo(normalAfterCasesInfo.retractedInfo))

        resNNInfo = exprNNInfo.alt(normalAfterCasesInfo).seq(finalizer1.notNullInfo)
        assignType(cpy.Try(tree)(expr2, cases2, finalizer1), expr2, cases2).withNotNullInfo(resNNInfo)

    open def typedTry(tree: untpd.ParsedTry, pt: Type)(using Context): Try =
        val cases: List[untpd.CaseDef] =
            match tree.handler:
            case Match(EmptyTree, cases): cases
            case EmptyTree: Nil
            case handler:
                handler1 = typed(handler, defn.FunctionType(1).appliedTo(defn.ThrowableType, pt))
                desugar.makeTryCase(handler1) :: Nil

        typedTry(untpd.Try(tree.expr, cases, tree.finalizer).withSpan(tree.span), pt)

    open def typedThrow(tree: untpd.Throw)(using Context): Tree =
        expr1 = typed(tree.expr, defn.ThrowableType)
        ctEvidence = checkCanThrow(expr1.tpe.widen, tree.span)
        var res := Throw(expr1).withSpan(tree.span)
        if Feature.ccEnabled and not ctEvidence.isEmpty and not ctx.isAfterTyper:
            # Record access to the CanThrow capabulity recovered in `capEvidence` by wrapping
            # the type of the `throw` (i.e. Nothing) in a `@requiresCapability` annotation.
            res :=
                Typed(
                    res,
                    TypeTree(AnnotatedType(res.tpe, Annotation(defn.RequiresCapabilityAnnot, ctEvidence, tree.span)))
                )
        res.withNotNullInfo(expr1.notNullInfo.terminatedInfo)

    open def typedSeqLiteral(tree: untpd.SeqLiteral, pt: Type)(using Context): SeqLiteral =
        elemProto =
            match pt.stripNull().elemType:
            case NoType: WildcardType
            case (bounds: TypeBounds): WildcardType(bounds)
            case elemtp: elemtp

        def assign(elems1: List[Tree], elemtpt1: Tree) =
            assignType(cpy.SeqLiteral(tree)(elems1, elemtpt1), elems1, elemtpt1)

        if (not tree.elemtpt.isEmpty):
            elemtpt1 = typed(tree.elemtpt, elemProto)
            elems1 = tree.elems.mapconserve(typed(_, elemtpt1.tpe))
            assign(elems1, elemtpt1)
        else:
            elems1 = tree.elems.mapconserve(typed(_, elemProto))

            elemtptType =  # generic empty Java varargs are of type Object[]
                if (isFullyDefined(elemProto, ForceDegree.none)): elemProto
                else if (tree.elems.isEmpty and tree.isInstanceOf[Trees.JavaSeqLiteral[?]]): defn.ObjectType
                else: TypeComparer.lub(elems1.tpes)

            elemtpt1 = typed(tree.elemtpt, elemtptType)
            assign(elems1, elemtpt1)

    open def typedInlined(tree: untpd.Inlined, pt: Type)(using Context): Tree =
        raise new UnsupportedOperationException("cannot type check a Inlined node")

    open def completeTypeTree(tree: untpd.TypeTree, pt: Type, original: untpd.Tree)(using Context): TypeTree =
        tree.withSpan(original.span).withAttachmentsFrom(original).withType:
            if isFullyDefined(pt, ForceDegree.flipBottom): pt
            else if ctx.reporter.errorsReported: UnspecifiedErrorType
            else: errorType(em"cannot infer type; expected type {pt} is not fully defined", tree.srcPos)

    open def typedTypeTree(tree: untpd.TypeTree, pt: Type)(using Context): Tree =
        match tree:
        case (tree: untpd.DerivedTypeTree):
            tree.ensureCompletions
            match tree.getAttachment(untpd.OriginalSymbol):
            case Some(origSym): tree.derivedTree(origSym).withSpan(tree.span)
            # btw, no need to remove the attachment. The typed
            # tree is different from the untyped one, so the
            # untyped tree is no longer accessed after all
            # accesses with typedTypeTree are done.
            case `None`: errorTree(tree, em"Something's wrong: missing original symbol for type tree")
        case _: completeTypeTree(InferredTypeTree(), pt, tree)

    open def typedInLambdaTypeTree(tree: untpd.InLambdaTypeTree, pt: Type)(using Context): Tree =
        tp =  # See InLambdaTypeTree logic in Namer#valOrDefDefSig.
            if tree.isResult: pt
            else:
                lambdaCtx = ctx.outersIterator.dropWhile(_.owner.name `ne` nme.ANON_FUN).next()
                # A lambda has at most one type parameter list followed by exactly one term parameter list.
                # Parameters are entered in order in the scope of the lambda.
                val (tsyms: List[TypeSymbol @unchecked], vsyms: List[TermSymbol @unchecked]) =
                    (lambdaCtx.scope.toList.partition(_.isType): @unchecked)
                tree.tpFun(tsyms, vsyms)

        completeTypeTree(InferredTypeTree(), tp, tree)

    open def typedContextBoundTypeTree(tree: untpd.ContextBoundTypeTree)(using Context): Tree =
        tycon = typedType(tree.tycon)
        def spliced(tree: Tree) = untpd.TypedSplice(tree)
        tparam = untpd.Ident(tree.paramName).withSpan(tree.span.withEnd(tree.span.point))
        if Feature.ccEnabled and typed(tparam).tpe.derivesFromCapSet:
            report.error(em"Capture variable `{tree.paramName}` cannot have a context bound.", tycon.srcPos)
        if tycon.tpe.typeParams.nonEmpty:
            tycon0 = tycon.withType(tycon.tpe.etaCollapse)
            typed(untpd.AppliedTypeTree(spliced(tycon0), tparam :: Nil))
        else if Feature.enabled(modularity) and tycon.tpe.member(tpnme.Self).symbol.isAbstractOrParamType:
            tparamSplice = untpd.TypedSplice(typedExpr(tparam))
            typed(untpd.RefinedTypeTree(spliced(tycon), List(untpd.TypeDef(tpnme.Self, tparamSplice))))
        else:
            def selfNote =
                if Feature.enabled(modularity): " and\ndoes not have an abstract type member named `Self` either"
                else: ""

            errorTree(tree, em"Illegal context bound: {tycon.tpe} does not take type parameters{selfNote}.")

    open def typedSingletonTypeTree(tree: untpd.SingletonTypeTree, pt: Type)(using Context): Tree =
        match tree.ref:
        case Annotated(parent, ann) if ctx.mode.`is`(Mode.InCaptureSet):
            # Types of the form `(ref @ann).type` arise as a result of parsing capabilities
            # in capture sets. Convert them to types `ref.type @ ann`. This is needed since
            # otherwise we try to type the widened type of `ref` which gives an error in `checkStable`.
            typedAnnotated(cpy.Annotated(tree)(untpd.SingletonTypeTree(parent), ann), pt)
        case _:
            ref1 = typedExpr(tree.ref, SingletonTypeProto)
            if ctx.mode.`is`(Mode.InCaptureSet) and ref1.symbol.isDummyCaptureParam:
                # When a dummy term capture variable is found, it is replaced with
                # the corresponding type references (stored in the underlying types).
                match ref1.tpe.widen:
                case (tref: TypeRef): return Ident(tref).withSpan(tree.span)
                case _: ()
            # Fall through to normal path if widened type is not a TypeRef
            # (can happen with naming conflicts #25025)
            checkStable(ref1.tpe, tree.srcPos, "singleton type")
            toNotNullSingletonTypeTree(assignType(cpy.SingletonTypeTree(tree)(ref1), ref1))

    open def typedRefinedTypeTree(tree: untpd.RefinedTypeTree)(using Context): TypTree =
        tpt1 = if tree.tpt == EmptyTree: TypeTree(defn.ObjectType) else: typedAheadType(tree.tpt)
        refineClsDef = desugar.refinedTypeToClass(tpt1, tree.refinements).withSpan(tree.span)
        refineCls = createSymbol(refineClsDef).asClass
        val TypeDef(_, impl: Template) = (typed(refineClsDef): @unchecked)
        refinements1 = impl.body
        seen = mutable.Set[Symbol]()
        for refinement in refinements1:  # TODO: get clarity whether we want to enforce these conditions
            typr.println(s"adding refinement {refinement}")
            checkRefinementNonCyclic(refinement, refineCls, seen)
            rsym = refinement.symbol
            rsym.setTargetName(EmptyTermName)
            # refinements can refine members with arbitrary target names, so we make their target names
            # polymorphic here in order to avoid to trigger the `member.isOverloaded` test below.
            if tpt1.tpe.typeSymbol == defn.PolyFunctionClass:
                match refinement:
                case DefDef(nme.apply, _ :: Nil | (TypeDefs(_) :: ValDefs(_) :: Nil), _, _): ()
                # ok; `[T](x: P): R` is the representation used before 3.10, it is
                # converted to `[T]: P => R` by `assignType`.
                case _:
                    report.error(
                        em"Malformed PolyFunction refinement,\n                  |only an `apply` method with one parameter list is allowed.",
                        refinement.srcPos
                    )
            else if rsym.info.isInstanceOf[PolyType] and rsym.allOverriddenSymbols.isEmpty:
                report.error(PolymorphicMethodMissingTypeInParent(rsym, tpt1.symbol), refinement.srcPos)
            member = refineCls.info.member(rsym.name)
            if (member.isOverloaded): report.error(OverloadInRefinement(rsym), refinement.srcPos)
        assignType(cpy.RefinedTypeTree(tree)(tpt1, refinements1), tpt1, refinements1, refineCls)

    open def typedAppliedTypeTree(tree: untpd.AppliedTypeTree)(using Context): Tree =
        tpt1 = withoutMode(Mode.Pattern)(typed(tree.tpt, AnyTypeConstructorProto))
        tparams = tpt1.tpe.dealiasKeepAnnotsAndOpaques.typeParams
        if tpt1.tpe.isError:
            args1 = tree.args.mapconserve(typedType(_))
            assignType(cpy.AppliedTypeTree(tree)(tpt1, args1), tpt1, args1)
        else if (tparams.isEmpty):
            report.error(TypeDoesNotTakeParameters(tpt1.tpe, tree.args), tree.srcPos)
            tpt1
        else:
            var args := tree.args

            args1 =
                if (args.length != tparams.length):
                    wrongNumberOfTypeArgs(tpt1.tpe, tparams, args, tree.srcPos)
                    args := args.take(tparams.length)

                # If type constructor is not a class type, we need to eliminate
                # any references to other parameter types of the underlying hk lambda
                # in order not to get orphan parameters. Test case in pos/i15564.scala.
                # Note 1: It would be better to substitute actual arguments for corresponding
                # formal parameters, but it looks very hard to do this at the point where
                # a bound type variable is created.
                # Note 2: If the type constructor is a class type, no sanitization is needed
                # since we can refer to the other paraeters with dependent types C[...]#X.
                def sanitizeBounds(bounds: Type, tycon: Type): Type =
                    def underlyingLambda(tp: Type): Type =
                        match tp:
                        case (tp: HKTypeLambda): tp
                        case (tp: TypeProxy): underlyingLambda(tp.superType)
                        case _: NoType

                    tl = underlyingLambda(tycon)

                    widenMap =
                        new TypeOps.AvoidMap:
                            def toAvoid(tp: NamedType) = False

                            override def apply(tp: Type): Type =
                                match tp:
                                case (tp: TypeParamRef) if tp.binder == tl: emptyRange
                                case _: super.apply(tp)

                    widenMap(bounds)

                def typedArg(arg: untpd.Tree, tparam: ParamInfo) =
                    def tparamBounds =
                        bounds = tparam.paramInfoAsSeenFrom(tpt1.tpe.appliedTo(tparams.map(_ => TypeBounds.empty)))
                        if tparam.isInstanceOf[Symbol]: bounds else: sanitizeBounds(bounds, tpt1.tpe)

                    val (desugaredArg, argPt) =
                        if ctx.mode.`is`(Mode.Pattern):
                            (if (untpd.isVarPattern(arg)): desugar.patternVar(arg) else: arg, tparamBounds)
                        else if ctx.mode.isQuotedPattern: (arg, tparamBounds)
                        else: (arg, WildcardType)
                    match arg:
                    case untpd.WildcardTypeBoundsTree() if tparam.paramInfo.isLambdaSub and tpt1.tpe.typeParamSymbols.nonEmpty:
                        # An unbounded `_` automatically adapts to type parameter bounds. This means:
                        # If we have wildcard application C[?], where `C` is a class replace
                        # with C[? >: L <: H] where `L` and `H` are the bounds of the corresponding
                        # type parameter in `C`.
                        # The transform does not apply for patterns, where empty bounds translate to
                        # wildcard identifiers `_` instead.
                        TypeTree(tparamBounds).withSpan(arg.span)
                    case _:
                        typedArg = typedType(desugaredArg, argPt, mapPatternBounds = True)
                        if typedArg.isType: typedArg.adaptCapSet(tparam.paramInfo)
                        else: desugaredArg.withType(UnspecifiedErrorType)

                args.zipWithConserve(tparams)(typedArg)

            paramBounds =
                tparams.lazyZip(args).map:
                    case (tparam, untpd.WildcardTypeBoundsTree()):
                        # if type argument is a wildcard, suppress kind checking since
                        # there is no real argument.
                        NoType
                    case (tparam, _): tparam.paramInfo.bounds

            var checkedArgs := preCheckKinds(args1, paramBounds)
            # check that arguments conform to bounds is done in phase PostTyper
            tycon = tpt1.symbol
            if tycon == defn.andType or tycon == defn.orType:
                checkedArgs := checkedArgs.mapconserve(arg => checkSimpleKinded(checkNoWildcard(arg)))
            else if tycon.isProvisional:
                # A type with Provisional flag is either an alias or abstract type.
                # If it is an alias type, it would mean the type is cyclic
                # If it is an abstract type, it would mean the type is an irreducible
                # application of a higher-kinded type to a wildcard argument.
                # Either way, the wildcard argument is illegal. The early test of
                # `checkNoWildcard` here is needed, so that we do not accidentally reduce
                # an application of a Provisional type away, which would mean that the type constructor
                # is no longer present on the right hand side. See neg/i15507.scala.
                checkedArgs := checkedArgs.mapconserve(checkNoWildcard)
            else if tycon == defn.throwsAlias and checkedArgs.length == 2 and checkedArgs(1).tpe.derivesFrom(defn.RuntimeExceptionClass):
                report.error(em"throws clause cannot be defined for RuntimeException", checkedArgs(1).srcPos)
            else if (ctx.isJava):
                if tycon `eq` defn.ArrayClass:
                    match checkedArgs:
                    case List(arg):
                        elemtp = arg.tpe.translateJavaArrayElementType
                        if (elemtp `ne` arg.tpe): checkedArgs := List(TypeTree(elemtp).withSpan(arg.span))
                    case _: ()
            assignType(cpy.AppliedTypeTree(tree)(tpt1, checkedArgs), tpt1, checkedArgs)

    private def typeIndexedLambdaTypeTree(tree: untpd.LambdaTypeTree, tparams: List[untpd.TypeDef], body: untpd.Tree)(using Context) =
        tparams1 = tparams.map(typed(_)).asInstanceOf[List[TypeDef]]
        body1 = typedType(body)
        assignType(cpy.LambdaTypeTree(tree)(tparams1, body1), tparams1, body1)

    open def typedLambdaTypeTree(tree: untpd.LambdaTypeTree)(using Context): Tree =
        val LambdaTypeTree(tparams, body) = tree
        index(tparams)
        typeIndexedLambdaTypeTree(tree, tparams, body)

    open def typedTermLambdaTypeTree(tree: untpd.TermLambdaTypeTree)(using Context): Tree =
        if Feature.enabled(Feature.modularity): errorTree(tree, em"Not yet implemented: (...) =>> ...")
        else: errorTree(tree, dependentMsg)

    open def typedMatchTypeTree(tree: untpd.MatchTypeTree, pt: Type)(using Context): Tree =
        bound1 =
            if (tree.bound.isEmpty and isFullyDefined(pt, ForceDegree.none)): TypeTree(pt)
            else: typed(tree.bound)

        sel1 = typed(tree.selector)
        sel1Tpe = sel1.tpe
        if sel1Tpe.isLambdaSub: report.error(MatchTypeScrutineeCannotBeHigherKinded(sel1Tpe), sel1.srcPos)
        pt1 = if (bound1.isEmpty): pt else: bound1.tpe
        cases1 = tree.cases.mapconserve(typedTypeCase(_, sel1Tpe, pt1))

        bound2 =
            if tree.bound.isEmpty:
                lub =
                    cases1.foldLeft(defn.NothingType: Type): (acc, case1) =>
                        if not acc.exists: NoType
                        else if case1.body.tpe.isProvisional: NoType
                        else: acc | TypeOps.avoid(case1.body.tpe, case1.pat.bindTypeSymbols)

                if lub.exists:
                    if not lub.isAny:
                        msg = em"Match type upper bound inferred as {lub}, where previously it was defaulted to Any"
                        warnOnMigration(msg, tree, `3.6`)
                    TypeTree(lub, inferred = True)
                else: bound1
            else: bound1

        assignType(cpy.MatchTypeTree(tree)(bound2, sel1, cases1), bound2, sel1, cases1)

    open def typedByNameTypeTree(tree: untpd.ByNameTypeTree)(using Context): ByNameTypeTree =
        match tree.result:
        case untpd.CapturesAndResult(refs, tpe):
            typedByNameTypeTree(cpy.ByNameTypeTree(tree)(untpd.makeRetaining(tpe, refs, tpnme.retainsByName)))
        case _:
            result1 = typed(tree.result)
            assignType(cpy.ByNameTypeTree(tree)(result1), result1)

    open def typedTypeBoundsTree(tree: untpd.TypeBoundsTree, pt: Type)(using Context): Tree =
        lazy val CapSetBot = untpd.TypeTree(defn.Caps_CapSet.typeRef)

        lazy val CapSetTop =
            untpd.makeRetaining(untpd.TypeTree(defn.Caps_CapSet.typeRef), Nil, tpnme.retainsCap).withSpan:
                tree.span

        val TypeBoundsTree(lo, hi, alias) = tree
        lo1 = typed(lo)
        hi1 = typed(hi)
        alias1 = typed(alias)
        isCap = tree.hasAttachment(CaptureVar)

        lo2 =
            if lo1.isEmpty:
                if Feature.ccEnabled and (isCap or hi1.tpe.derivesFromCapSet): typed(CapSetBot)
                else: typed(untpd.TypeTree(defn.NothingType))
            else: lo1

        hi2 =
            if hi1.isEmpty:
                if Feature.ccEnabled and (isCap or lo1.tpe.derivesFromCapSet): typed(CapSetTop)
                else: typed(untpd.TypeTree(defn.AnyType))
            else: hi1

        assignType(cpy.TypeBoundsTree(tree)(lo2, hi2, alias1), lo2, hi2, alias1)
    end typedTypeBoundsTree

    open def typedBind(tree: untpd.Bind, pt: Type)(using Context): Tree =
        if not isFullyDefined(pt, ForceDegree.all):
            return errorTree(tree, em"expected type of {tree} is not fully defined")
        body1 = typed(tree.body, pt)

        # When we pattern match a named tuple, both the named tuple pattern and the
        # regular tuple pattern are desugared to a regular tuple unapply.
        # If the pattern (body) is a named tuple pattern, we give the binding
        # a named tuple type using pt; otherwise we give it the regular tuple type.
        # For example, in `case x @ (a = 1, b = 2)`, the type of `x` will be `(a: Int, b: Int)`;
        # in `case x @ (a, b)`, the type of `x` will be `(Int, Int)`.
        def isNamedTuplePattern =
            ctx.mode.`is`(Mode.Pattern) and pt.dealias.isNamedTupleType and tree.body.matchWith:
                case untpd.Tuple((_: NamedArg) :: _): True
                case _: False

        match body1:
        case UnApply(fn, Nil, arg :: Nil) if fn.symbol.exists and (fn.symbol.owner.derivesFrom(defn.TypeTestClass) or fn.symbol.owner == defn.ClassTagClass) and not body1.tpe.isError:
            # A typed pattern `x @ (e: T)` with an implicit `tt: TypeTest[T]` or `ctag: ClassTag[T]`
            # was rewritten to `x @ tt(e)` `x @ ctag(e)` by `tryWithTypeTest`.
            # Rewrite further to `tt(x @ e)` or `ctag(x @ e)`
            tpd.cpy.UnApply(body1)(
                fn,
                Nil,
                typed(untpd.Bind(tree.name, untpd.TypedSplice(arg)).withSpan(tree.span), arg.tpe) :: Nil
            )
        case _:
            var name := tree.name
            if (name == nme.WILDCARD and tree.mods.`is`(Given)):
                val Typed(_, tpt) = (tree.body: @unchecked)
                name := desugar.inventGivenName(tpt)
            if (name == nme.WILDCARD): body1
            else:
                # In `x @ Nil`, `Nil` is a _stable identifier pattern_ and will be compiled
                # to an `==` test, so the type of `x` is unrelated to the type of `Nil`.
                # Similarly, in `x @ 1`, `1` is a _literal pattern_ and will also be compiled
                # to an `==` test.
                # See i3200*.scala and https://github.com/scala/bug/issues/1503.
                isStableIdentifierOrLiteral =
                    body1.isInstanceOf[RefTree] and not isWildcardArg(body1) or body1.isInstanceOf[Literal]

                # and implicit scopes.
                # run/t2755.scala fails to compile if this subtype test is omitted
                # and the else clause is changed to `body1.tpe & pt`. What
                # happens is that we get either an Array[Float] or an Array[T]
                # where T is GADT constrained to := Float. But the case body
                # compiles only if the bound variable is Array[Float]. If
                # it is Array[T] we get an implicit not found. To avoid fragility
                # wrt to operand order for `&`, we include the explicit subtype test here.
                # See also #5649.
                symTp =  # There is some strange interaction with gadt matching.
                    if isStableIdentifierOrLiteral or isNamedTuplePattern: pt
                    else if isSpread(body1) or pt == defn.ImplicitScrutineeTypeRef or pt.isBottomType or body1.tpe <:< pt:
                        body1.tpe
                    else:
                        match body1.tpe:
                        case (btpe: TypeRef) if btpe.symbol == defn.TupleXXLClass and pt.tupleElementTypes.isDefined:
                            # leave the original tuple type; don't mix with & TupleXXL which would only obscure things
                            pt
                        case _: body1.tpe & pt

                sym = newPatternBoundSymbol(name, symTp, tree.span)
                if (pt == defn.ImplicitScrutineeTypeRef or tree.mods.`is`(Given)): sym.setFlag(Given)
                if (ctx.mode.`is`(Mode.InPatternAlternative)):
                    report.error(IllegalVariableInPatternAlternative(sym.name), tree.srcPos)
                assignType(cpy.Bind(tree)(name, body1), sym)

    open def typedAlternative(tree: untpd.Alternative, pt: Type)(using Context): Alternative =
        nestedCtx = ctx.addMode(Mode.InPatternAlternative)

        def ensureValueTypeOrWildcard(tree: Tree) =
            if tree.tpe.isValueTypeOrWildcard: tree
            else:
                assert(ctx.reporter.errorsReported)
                tree.withType(defn.AnyType)

        preGadt = nestedCtx.gadt
        var gadtConstrs: mutable.ArrayBuffer[GadtConstraint] := mutable.ArrayBuffer.empty

        trees1 =
            tree.trees.mapconserve: t =>
                nestedCtx.gadtState.restore(preGadt)
                res = typed(t, pt)(using nestedCtx)
                gadtConstrs += nestedCtx.gadt
                res
            .mapconserve(ensureValueTypeOrWildcard)

        # Look for the necessary constraint that is subsumed by all alternatives.
        # Use that constraint as the outcome if possible, otherwise fallback to not using
        # GADT reasoning for soundness.
        match TypeComparer.necessaryGadtConstraint(gadtConstrs.toList, preGadt):
        case Some(constr): nestedCtx.gadtState.restore(constr)
        case `None`: nestedCtx.gadtState.restore(preGadt)
        assignType(cpy.Alternative(tree)(trees1), trees1)

    open def annotContext(mdef: untpd.Tree, sym: Symbol)(using Context): Context =
        """ The context to be used for an annotation of `mdef`.
            This should be the context enclosing `mdef`, or if `mdef` defines a parameter
            the context enclosing the owner of `mdef`.
            Furthermore, we need to make sure that annotation trees are evaluated
            with an owner that is not the enclosing class since otherwise locally
            defined symbols would be entered as class members.
        """
        def isInner(owner: Symbol) = owner == sym or sym.`is`(Param) and owner == sym.owner
        outer = ctx.outersIterator.dropWhile(c => isInner(c.owner)).next()
        def local: FreshContext = outer.fresh.setOwner(newLocalDummy(sym.owner))

        ctx0 =
            match sym.owner.infoOrCompleter:
            case (completer: (_: Namer).Completer) if sym.`is`(Param) and completer.completerTypeParams(sym).nonEmpty:
                # Create a new local context with a dummy owner and a scope containing the
                # type parameters of the enclosing method or class. Thus annotations can see
                # these type parameters. See i12953.scala for a test case.
                local.setScope(newScopeWith(*completer.completerTypeParams(sym)))
            case _: if outer.owner.isClass: local else: outer

        ctx0.addMode(Mode.InAnnotation)

    open def completeAnnotations(mdef: untpd.MemberDef, sym: Symbol)(using Context): Unit =
        # necessary to force annotation trees to be computed.
        sym.annotations.foreach(_.ensureCompleted)
        lazy val annotCtx = annotContext(mdef, sym)
        # necessary in order to mark the typed ahead annotations as definitely typed:
        for annot in mdef.mods.annotations:
            annot1 = typedAnnotation(annot)(using annotCtx)
            checkAnnotApplicable(annot1, sym)
            if Annotations.annotClass(annot1) == defn.NowarnAnnot: registerNowarn(annot1, mdef)

    open def typedAnnotation(annot: untpd.Tree)(using Context): Tree =
        typedAnnot = withMode(Mode.InAnnotation)(typed(annot))
        checkAnnotClass(checkAnnotArgs(typedAnnot))

    open def registerNowarn(tree: Tree, mdef: untpd.Tree)(using Context): Unit =
        annot = Annotations.Annotation(tree)
        argPos = annot.argument(0).getOrElse(tree).sourcePos

        conf =
            annot.argumentConstantString(0).getOrElse:
                match annot.argument(0):
                case Some(t: Select) if t.name.`is`(DefaultGetterName): ""  # default argument used for `@nowarn` and `@nowarn()`
                case _:
                    report.warning(s"filter needs to be a compile-time constant string", argPos)
                    "none"  # not a -Wconf filter, mapped to MessageFilter.None by registerNowarn

        ctx.run.nn.suppressions.registerNowarn(tree.sourcePos, mdef.span)(conf, argPos)

    private inline def excludeDeferredGiven(rhs: untpd.Tree, sym: Symbol)(inline typed: untpd.Tree => Tree)(using Context): Tree =
        """ Run `typed` on `rhs` except if `rhs` is the right hand side of a deferred given,
            in which case the empty tree is returned.
        """
        match rhs:
        case (rhs: RefTree) if rhs.name == nme.deferred and sym.isAllOf(DeferredGivenFlags, butNot = Param):
            EmptyTree
        case _: typed(rhs)

    open def typedValDef(vdef: untpd.ValDef, sym: Symbol)(using Context): Tree =
        ctx.profiler.onTypedDef(sym):
            val ValDef(name, tpt, _) = vdef
            checkNonRootName(vdef.name, vdef.nameSpan)
            completeAnnotations(vdef, sym)
            if sym.`is`(Implicit): checkImplicitConversionDefOK(sym)
            if sym.`is`(Module): checkNoModuleClash(sym)
            else if sym.info.derivesFrom(defn.ErasedClass):
                if sym.isAllOf(Given | Lazy) and not vdef.mods.mods.exists(_.flags.`is`(Lazy)):
                    # reset implied Lazy flag of givens, but keep explicit modifier
                    sym.resetFlag(Lazy)
                checkErasedOK(sym)
                sym.setFlag(Erased)
            tpt1 = checkSimpleKinded(typedType(tpt))

            rhs1 =
                match vdef.rhs:
                case Ident(nme.WILDCARD) as rhs: rhs.withType(tpt1.tpe)
                case rhs: excludeDeferredGiven(rhs, sym)(typedExpr(_, tpt1.tpe.widenExpr))

            vdef1 = assignType(cpy.ValDef(vdef)(name, tpt1, rhs1), sym)
            migrate(ImplicitToGiven.valDef(vdef1))
            vdef2 = postProcessInfo(vdef1, sym)
            if (not ctx.isAfterInlining): vdef2.setDefTree
            nnInfo = rhs1.notNullInfo
            vdef2.withNotNullInfo(if sym.`is`(Lazy): nnInfo.retractedInfo else: nnInfo)

    private def retractDefDef(sym: Symbol)(using Context): Tree =
        # it's a discarded method (synthetic case class method or synthetic java record constructor or overridden member), drop it
        val canBeInvalidated: Boolean =
            sym.`is`(Synthetic)
            and (desugar.isRetractableCaseClassMethodName(sym.name) or (sym.owner.isJavaRecord and sym.`is`(Method)))

        assert(canBeInvalidated)
        sym.owner.info.decls.openForMutations.unlink(sym)
        EmptyTree

    open def typedDefDef(ddef: untpd.DefDef, sym: Symbol)(using Context): Tree =
        if not sym.info.exists: retractDefDef(sym)
        else:
            ctx.profiler.onTypedDef(sym):
                val DefDef(name, paramss, tpt, _) = ddef
                checkNonRootName(ddef.name, ddef.nameSpan)
                completeAnnotations(ddef, sym)
                paramss1 = paramss.nestedMapConserve(typed(_)).asInstanceOf[List[ParamClause]]
                for case ValDefs(vparams) in paramss1:
                    if not ctx.isAfterTyper and not sym.`is`(Synthetic):
                        vparams.foldLeft(mutable.Set.empty[Name]): (seen, p) =>
                            if seen(p.name): report.error(em"parameter name must be distinct from deprecated name", p.srcPos)
                            for annot in p.symbol.getAnnotation(defn.DeprecatedNameAnnot):
                                if annot.hasExplicitArgument(0):
                                    match annot.argumentConstantStringOrSymbol(0):
                                    case Some(nm0):
                                        nm = nm0.toTermName
                                        if seen(nm):
                                            report.error(em"deprecated parameter name must be distinct from other names", annot.tree.srcPos)
                                        seen.addOne(nm)
                                    case `None`:
                                        report.error(
                                            em"the first argument of {hl("@deprecatedName")} must be a constant",
                                            annot.tree.srcPos
                                        )
                            seen.addOne(p.name)
                    checkNoForwardDependencies(vparams)
                if (sym.isOneOf(GivenOrImplicit)): checkImplicitConversionDefOK(sym)
                tpt1 = checkSimpleKinded(typedType(tpt))
                rhsCtx = ctx.fresh

                tparamss =
                    paramss1.collect:
                        case untpd.TypeDefs(tparams): tparams

                # Register GADT constraint for class type parameters from outer to inner class definition. (Useful when nested classes exist.) But do not cross a function definition.
                if sym.flags.`is`(Method):
                    rhsCtx.setFreshGADTBounds
                    ctx.outer.outersIterator.takeWhile(not _.owner.`is`(Method)).filter(ctx => ctx.owner.isClass and ctx.owner.typeParams.nonEmpty).toList.reverse.foreach: ctx =>
                        rhsCtx.gadtState.addToConstraint(ctx.owner.typeParams)
                if tparamss.nonEmpty:
                    rhsCtx.setFreshGADTBounds
                    tparamSyms = tparamss.flatten.map(_.symbol)
                    if not sym.isConstructor:
                        # we're typing a polymorphic definition's body,
                        # so we allow constraining all of its type parameters
                        # constructors are an exception as we don't allow constraining type params of classes
                        rhsCtx.gadtState.addToConstraint(tparamSyms)
                    else if not sym.isPrimaryConstructor: linkConstructorParams(sym, tparamSyms, rhsCtx)
                if sym.isInlineMethod: rhsCtx.addMode(Mode.InlineableBody)
                if sym.`is`(ExtensionMethod): rhsCtx.addMode(Mode.InExtensionMethod)

                rhs1 =
                    excludeDeferredGiven(ddef.rhs, sym): rhs =>
                        match PrepareInlineable.dropInlineIfError(sym, if sym.isScala2Macro: typedScala2MacroBody(rhs)(using rhsCtx) else: typedExpr(rhs, tpt1.tpe.widenExpr)(using rhsCtx)):
                        case Typed(outer, _) as typed if typed.hasAttachment(InsertedTyped): outer
                        case other: other

                if sym.isInlineMethod:
                    if StagingLevel.level > 0: report.error("inline def cannot be within quotes", sym.sourcePos)
                    if sym.`is`(Given) and untpd.stripBlock(untpd.unsplice(ddef.rhs)).isInstanceOf[untpd.Function]:
                        report.warning(InlineGivenShouldNotBeFunction(), ddef.rhs.srcPos)
                    rhsToInline = PrepareInlineable.wrapRHS(ddef, tpt1, rhs1)
                    PrepareInlineable.registerInlineInfo(sym, rhsToInline)
                if sym.isConstructor:
                    if sym.`is`(Inline): report.error("constructors cannot be `inline`", ddef)
                    if sym.targetName != sym.name:
                        report.error(em"@targetName annotation may not be used on a constructor", ddef.srcPos)
                    if sym.isPrimaryConstructor:
                        if sym.owner.`is`(Case):
                            for params in paramss1.dropWhile(TypeDefs.unapply(_).isDefined).take(1):
                                for case (param: ValDef) in params:
                                    if defn.isContextFunctionType(param.tpt.tpe):
                                        report.error("case class element cannot be a context function", param.srcPos)
                    else:
                        for params in paramss1:
                            for param in params:
                                checkRefsLegal(param, sym.owner, (name, sym) => sym.`is`(TypeParam), "secondary constructor")

                        def checkThisConstrCall(tree: Tree): Unit =
                            match tree:
                            case (app: Apply) if untpd.isSelfConstrCall(app):
                                if not sym.`is`(Synthetic) and sym.span.exists and app.symbol.span.exists and sym.span.start <= app.symbol.span.start and tree.span.exists and not tree.span.isSynthetic:
                                    report.error("secondary constructor must call a preceding constructor", app.srcPos)
                                if Feature.ccEnabled: Setup.recordParamAliases(sym, app)
                            case Block(call :: _, expr):
                                checkThisConstrCall(call)
                                checkThisConstrCall(expr)
                            case _: ()

                        checkThisConstrCall(rhs1)
                if sym.`is`(Method) and sym.owner.denot.isRefinementClass:
                    for annot in sym.paramSymss.flatten.filter(_.isTerm).flatMap(_.getAnnotation(defn.ImplicitNotFoundAnnot)):
                        report.warning(
                            i"The annotation {defn.ImplicitNotFoundAnnot} is not allowed on parameters of methods defined inside a refinement and it will have no effect",
                            annot.tree.sourcePos
                        )
                ddef2 = assignType(cpy.DefDef(ddef)(name, paramss1, tpt1, rhs1), sym)
                migrate(ImplicitToGiven.defDef(ddef2))
                postProcessInfo(ddef2, sym)
                #todo: make sure dependent method types do not depend on implicits or by-name params

    #[protected]# open def postProcessInfo(mdef: MemberDef, sym: Symbol)(using Context): MemberDef =
        """ (1) Check that the signature of the class member does not return a repeated parameter type
            (2) Make sure the definition's symbol is `sym`.
            (3) Set the `defTree` of `sym` to be `mdef`.
        """
        if (not sym.isOneOf(Synthetic | InlineProxy | Param) and sym.info.finalResultType.isRepeatedParam):
            report.error(em"Cannot return repeated parameter type {sym.info.finalResultType}", sym.srcPos)
        mdef.ensureHasSym(sym)
        if (not ctx.isAfterInlining): mdef.setDefTree else: mdef

    open def typedTypeDef(tdef: untpd.TypeDef, sym: Symbol)(using Context): Tree =
        ctx.profiler.onTypedDef(sym):
            val TypeDef(name, rhs) = tdef
            completeAnnotations(tdef, sym)

            rhs1 =
                match tdef.rhs:
                case LambdaTypeTree(tparams, body) as rhs: typeIndexedLambdaTypeTree(rhs, tparams, body)
                case rhs: typedType(rhs)

            if sym.isOpaqueAlias:
                checkFullyAppliedType(rhs1, "Opaque type alias must be fully applied, but ")
                checkNoContextFunctionType(rhs1)
            var attachCap := False
            if Feature.ccEnabled:
                isCap = tdef.hasAttachment(CaptureVar)
                match rhs1:
                case TypeBoundsTree(lo, hi, _):
                    loIsCap = lo.tpe.derivesFromCapSet
                    hiIsCap = hi.tpe.derivesFromCapSet
                    if not isCap and (loIsCap ^ hiIsCap):
                        report.error(
                            em"Illegal type bounds: >: {lo} <: {hi}. Capture-set bounds cannot be mixed with type bounds of other kinds",
                            rhs.srcPos
                        )
                    if isCap and not (loIsCap and hiIsCap):
                        report.error(
                            em"Illegal type bounds: >: {lo} <: {hi}. {name}^ can only have capture sets as bounds",
                            rhs.srcPos
                        )
                    attachCap := not isCap and loIsCap and hiIsCap
                case LambdaTypeTree(_, _) if isCap:
                    report.error(
                        em"`{name}` cannot have type parameters, because it ranges over capture sets",
                        rhs.srcPos
                    )
                case _: ()
            res = assignType(cpy.TypeDef(tdef)(name, rhs1), sym)
            res.ensureHasSym(sym)
            if Feature.ccEnabled and attachCap: res.putAttachment(CaptureVar, ())
            res

    open def typedClassDef(cdef: untpd.TypeDef, cls: ClassSymbol)(using Context): Tree =
        ctx.profiler.onTypedDef(cls):
            if (not cls.info.isInstanceOf[ClassInfo]): return EmptyTree.assertingErrorsReported
            val TypeDef(name, Template(constr, _, _self_, _) as impl) = (cdef: @unchecked)
            parents = impl.parents
            superCtx = ctx.superCallContext
            seenParents = mutable.Set.empty[Symbol]

            def typedParent(tree: untpd.Tree): Tree =
                parent =
                    match tree:
                    case (_: untpd.Apply): typedExpr(tree)(using superCtx)
                    case _: typedType(tree)(using superCtx)

                psym = parent.tpe.dealias.typeSymbol
                if seenParents.contains(psym) and not cls.isRefinementClass:
                    # Desugaring can add parents to classes, but we don't want to emit an
                    # error if the same parent was explicitly added in user code.
                    if not tree.span.isSourceDerived: return EmptyTree
                    if not ctx.isAfterTyper: report.error(em"{psym} is extended twice", tree.srcPos)
                else: seenParents += psym
                result = ensureConstrCall(cls, parent, psym)(using superCtx)
                if parent.isType:
                    if not result.symbol.info.takesImplicitParams: checkSimpleKinded(parent)
                    # allow missing type parameters if there are implicit arguments to pass
                    # since we can infer type arguments from them
                    constr = psym.primaryConstructor
                    if psym.`is`(Trait) and constr.exists and not cls.isRefinementClass:
                        ensureAccessible(constr.termRef, superAccess = True, tree.srcPos)
                else: checkParentCall(result, cls)
                if cls.`is`(Case): checkCaseInheritance(psym, cls, tree.srcPos)
                result

            def ensureCorrectSuperClass(): Unit =
                parents0 = cls.classInfo.declaredParents
                match parents0:
                case AnnotatedType(sc, ann) :: rest if ann.symbol == defn.ProvisionalSuperClassAnnot:
                    parents1 = ensureFirstIsClass(cls, rest)
                    if parents1.head `ne` sc: typr.println(i"improved provisional superclass {sc} to {parents1.head}")
                    cls.info := cls.classInfo.derivedClassInfo(declaredParents = parents1)
                case _: ()

            def parentTrees(parents: List[Type], ptrees: List[Tree]): List[Tree] =
                """ Augment `ptrees` to have the same class symbols as `parents`. Generate TypeTrees
                    or New trees to fill in any parents for which no tree exists yet.
                """
                if ptrees.exists(_.tpe.isError): ptrees
                else:
                    match parents:
                    case parent :: parents1:
                        psym = parent.classSymbol

                        def hasSameParent(ptree: Tree) =
                            psym == (if ptree.symbol.isConstructor: ptree.symbol.owner else: ptree.tpe.classSymbol)

                        match ptrees:
                        case ptree :: ptrees1 if hasSameParent(ptree): ptree :: parentTrees(parents1, ptrees1)
                        case ptree :: ptrees1 if ptrees1.exists(hasSameParent): ptree :: parentTrees(parents, ptrees1)
                        case _:
                            val added: Tree =
                                ensureConstrCall(cls, TypeTree(parent).withSpan(cdef.nameSpan.focus), psym)(using superCtx)

                            added :: parentTrees(parents1, ptrees)
                    case _: ptrees

            def classExistsOnSelf(decls: Scope, _self_ : tpd.ValDef): Boolean =
                """ Checks if one of the decls is a type with the same name as class type member in selfType"""
                selfType = _self_.tpt.tpe
                if (not selfType.exists or (selfType.classSymbol `eq` cls)): False
                else:
                    def memberInSelfButNotThis(decl: Symbol) =
                        selfType.member(decl.name).symbol.filter(other => other.isClass and other.owner != cls)

                    decls.iterator.filter(_.isType).foldLeft(False): (foundRedef, decl) =>
                        other = memberInSelfButNotThis(decl)
                        if (other.exists):
                            msg = CannotHaveSameNameAs(decl, other, CannotHaveSameNameAs.DefinedInSelf(_self_))
                            report.error(msg, decl.srcPos)
                        foundRedef or other.exists

            def addParentRefinements(body: List[Tree])(using Context): List[Tree] =
                """ Add all parent refinement symbols as declarations to this class"""
                match cdef.getAttachment(ParentRefinements):
                case Some(refinedSyms):
                    refinements =
                        refinedSyms.map: sym =>
                            local:
                                if sym.isType: TypeDef(sym.asType)
                                else if sym.`is`(Method): DefDef(sym.asTerm)
                                else: ValDef(sym.asTerm)
                            .withSpan(impl.span.startPos).withAttachment(RefinementFromParent, ())

                    body ++ refinements
                case `None`: body

            def implementDeferredGivens(body: List[Tree]): List[Tree] =
                """ Implement givens that were declared with a `deferred` rhs.
                    The given value matching the declared type is searched in a
                    context directly enclosing the current class, in which all given
                    parameters of the current class are also defined.
                """
                if cls.`is`(Trait) or ctx.isAfterTyper: body
                else:
                    def isGivenValue(mbr: TermRef) =
                        dcl = mbr.symbol
                        if dcl.`is`(Method):
                            report.error(
                                em"Cannnot infer the implementation of the deferred {dcl.showLocated}\n                  |since that given is parameterized. An implementing given needs to be written explicitly.",
                                cdef.srcPos
                            )
                            False
                        else: True

                    def willBeimplementedInParentClass(m: TermRef) =
                        superCls = cls.superClass
                        superCls.exists and superCls.asClass.baseClasses.contains(m.symbol.owner)

                    def givenImpl(mbr: TermRef): ValDef | {EmptyTree} =
                        dcl = mbr.symbol
                        target = dcl.info.asSeenFrom(cls.thisType, dcl.owner)
                        constr = cls.primaryConstructor
                        usingParamAccessors = cls.paramAccessors.filter(_.`is`(Given))
                        paramScope = newScopeWith(*usingParamAccessors)
                        searchCtx = ctx.outer.fresh.setScope(paramScope)
                        # Before losing the reference to ctx.owner
                        # when calling implicitArgTree with searchCtx,
                        # let's store ctx.owner as the fallback "responsibleForImports"
                        # in DependencyRecorder.  That way, if we end up recording any dependencies
                        # we use ctx.owner as the "fromClass" rather than emitting a warning
                        # (because ctx.compilationUnit.tpdTree is still EmptyTree during typer).
                        # For example, to record mirror dependencies, see i23049.
                        depRecorder = ctx.compilationUnit.depRecorder
                        responsibleForImports = depRecorder._responsibleForImports
                        if responsibleForImports == None: depRecorder._responsibleForImports := ctx.owner

                        rhs =
                            implicitArgTree(target, cdef.span, where = i"inferring the implementation of the deferred {dcl.showLocated}")(using searchCtx)

                        if responsibleForImports == None: depRecorder._responsibleForImports := None

                        impl =
                            dcl.copy(cls, flags = dcl.flags &~ (HasDefault | Deferred) | Final | Override, info = target, coord = rhs.span).entered.asTerm

                        def anchorParams =
                            new TreeMap:
                                override def transform(tree: Tree)(using Context): Tree =
                                    match tree:
                                    case (id: Ident) if usingParamAccessors.contains(id.symbol): self.cpy.Select(id)(This(cls), id.name)
                                    case _: super.transform(tree)

                        match rhs.tpe:
                        case (tp: NamedType) if tp.prefix.typeSymbol == cls and tp.name == mbr.name and not tp.typeSymbol.`is`(Method):
                            report.error(
                                em"Inferred implementation of the deferred {dcl.showLocated} is self-recursive.\n                    |An implementing given needs to be written explicitly.",
                                cdef.srcPos
                            )
                            EmptyTree
                        case _: ValDef(impl, anchorParams.transform(rhs)).withSpan(impl.span.endPos)
                    end givenImpl

                    #.showing(i"impl def givens for $cls/$result")

                    #.showing(i"impl def filtered givens for $cls/$result")
                    givenImpls =  # only implement the given in the topmost class
                        cls.thisType.implicitMembers.filter(_.symbol.isAllOf(DeferredGivenFlags, butNot = Param)).filter(not willBeimplementedInParentClass(_)).filter(isGivenValue).map:
                            givenImpl

                    body ++ givenImpls
            end implementDeferredGivens

            def addIndirectInlineRetainers(body: List[Tree]): List[Tree] =
                """ For an abstract member of `cls` that is only implemented indirectly, by an inline
                    method from an unrelated base class (i.e. that method's own hierarchy doesn't
                    directly override the abstract member), synthesize a private, non-inline helper
                    in `cls` whose body inline-expands a call to that method. When the referenced inline
                    method is erased, the helper will take it's place for runtime invocations.
                """
                if ctx.isAfterTyper or cls.isRefinementClass: body
                else:
                    def hasMatchingInlineMethod(cls: ClassSymbol, sym: Symbol) =
                        cls.baseClasses.tail.exists(_.info.decl(sym.name).symbol.isInlineMethod)

                    def alreadyHandledByBaseClass(cls: ClassSymbol, sym: Symbol, impl: Symbol) =
                        cls.baseClasses.tail.exists(bc => bc.derivesFrom(sym.owner) and bc.derivesFrom(impl.owner))

                    indirectBodyRetainers =  # let's not interfere with inline traits
                        [Inlines.indirectBodyRetainer(sym, impl, cls)
                        for bc in cls.baseClasses.tail
                        for sym in bc.info.decls.toList
                        if local:
                            sym.`is`(DeferredTerm) and not sym.`is`(JavaDefined) and hasMatchingInlineMethod(cls, sym)
                            and not RefChecks.ignoreDeferred(cls, sym, checkJavaErasedOverriding = False)
                        for impl = RefChecks.implementationOf(cls, sym).toDenot(cls.thisType).symbol
                        if local:
                            impl.exists and not impl.owner.flags.`is`(Flags.Inline) and not impl.allOverriddenSymbols.contains(sym) and impl.isInlineMethod
                            and not alreadyHandledByBaseClass(cls, sym, impl)
                        ]

                    body ++ indirectBodyRetainers
            end addIndirectInlineRetainers

            ensureCorrectSuperClass()
            completeAnnotations(cdef, cls)
            constr1 = typed(constr).asInstanceOf[DefDef]

            parents1 =
                parentTrees(
                    cls.classInfo.declaredParents,
                    parents.mapconserve(typedParent).filterConserve(not _.isEmpty)
                )

            firstParentTpe = parents1.head.tpe.dealias
            firstParent = firstParentTpe.typeSymbol
            checkEnumParent(cls, firstParent)
            if defn.ScalaValueClasses()(cls) and Feature.shouldBehaveAsScala2: constr1.symbol.resetFlag(Private)

            # If original type of self ValDef was a DerivedTypeTree, its type was
            #  not given explicitly, and the ValDef exists only in order to introduce
            #  a name alias for `this`. In this case represent the `tpt` of the ValDef
            #  as an InferredTypeTree.
            def tweakSelf(self1: ValDef, orig: untpd.ValDef): ValDef =
                if untpd.hasDerivedTree(orig.tpt):
                    tpd.cpy.ValDef(self1)(tpt = tpd.cpy.TypeTree(self1.tpt)(inferred = True))
                else: self1

            self1 = tweakSelf(typed(_self_)(using ctx.outer).asInstanceOf[ValDef], _self_)  # outer context where class members are not visible
            if (self1.tpt.tpe.isError or classExistsOnSelf(cls.unforcedDecls, self1)):
                # fail fast to avoid typing the body with an error type
                cdef.withType(UnspecifiedErrorType)
            else:
                dummy = localDummy(cls, impl)

                body1 =
                    addIndirectInlineRetainers:
                        implementDeferredGivens:
                            addParentRefinements:
                                addAccessorDefs(cls, typedStats(impl.body, dummy)(using ctx.inClassContext(self1.symbol))._1)

                if not ctx.isAfterTyper and cls.isInlineTrait:
                    body1.map(_.symbol).filter(_.isInlineTrait).foreach: innerInlTrait =>
                        report.error(
                            em"Implementation restriction: an inline trait cannot be defined inside of another inline trait",
                            innerInlTrait.srcPos
                        )
                    membersToInline = body1.filter(member => Inlines.isInlineableFromInlineTrait(cls, member))
                    membersToInline.foreach:
                        case (tdef: TypeDef) if tdef.symbol.isClass:
                            def rec(paramss: List[List[Symbol]]): Unit =
                                match paramss:
                                case (param :: _) :: _ if param.isTerm:
                                    report.error(
                                        em"Implementation restriction: inner classes inside inline traits cannot have term parameters",
                                        param.srcPos
                                    )
                                case _ :: paramss: rec(paramss)
                                case _: ()

                            rec(tdef.symbol.primaryConstructor.paramSymss)
                        case _: ()
                    wrappedMembersToInline = Block(membersToInline, unitLiteral).withSpan(cdef.span)
                    PrepareInlineable.registerInlineInfo(cls, wrappedMembersToInline)
                checkNoDoubleDeclaration(cls)
                impl1 = cpy.Template(impl)(constr1, parents1, Nil, self1, body1).withType(dummy.termRef)
                migrate(AppToMain.rewrite(cdef, impl, impl1, cls))
                if (not cls.isOneOf(AbstractOrTrait) and not ctx.isAfterTyper):
                    checkRealizableBounds(cls, cdef.sourcePos.withSpan(cdef.nameSpan))
                if cls.isEnum or not cls.isRefinementClass and firstParentTpe.classSymbol.isEnum:
                    checkEnum(cdef, cls, firstParent)
                cdef1 = assignType(cpy.TypeDef(cdef)(name, impl1), cls)

                reportDynamicInheritance =
                    ctx.phase.isTyper and cdef1.symbol.ne(defn.DynamicClass) and cdef1.tpe.derivesFrom(defn.DynamicClass)
                    and not Feature.dynamicsEnabled

                if (reportDynamicInheritance):
                    severity =
                        if parents1.exists(_.tpe.isRef(defn.DynamicClass)): report.Severity.Error
                        else: report.Severity.FeatureWarning

                    report.featureWarning(
                        nme.dynamics.toString,
                        "extension of type scala.Dynamic",
                        cls,
                        severity,
                        cdef.srcPos
                    )
                checkNonCyclicInherited(cls.thisType, cls.info.parents, cls.info.decls, cdef.srcPos)
                # check value class constraints
                checkDerivedValueClass(cdef, cls, body1)
                effectiveOwner = cls.owner.skipWeakOwner
                if cls.`is`(ModuleClass) and effectiveOwner.`is`(Trait) and not effectiveOwner.derivesFrom(defn.ObjectClass):
                    report.error(em"{cls} cannot be defined in universal {effectiveOwner}", cdef.srcPos)
                # Temporarily set the typed class def as root tree so that we have at least some
                # information in the IDE in case we never reach `SetRootTree`.
                if (ctx.mode.`is`(Mode.Interactive) and ctx.settings.YretainTrees.value):
                    cls.rootTreeOrProvider := cdef1
                for deriver in cdef.removeAttachment(AttachedDeriver): cdef1.putAttachment(AttachedDeriver, deriver)
                cdef1

    # todo later: check that
    #  1. If class is non-abstract, it is instantiatable:
    #  - self type is s supertype of own type
    #  - all type members have consistent bounds
    # 2. all private type members have consistent bounds
    # 3. Types do not override classes.
    # 4. Polymorphic type defs override nothing.

    #[protected]# open def addAccessorDefs(cls: Symbol, body: List[Tree])(using Context): List[Tree] =
        PrepareInlineable.addAccessorDefs(cls, body)

    # Annotations are represented as traits with constructors, but should
    # never be called as such outside of annotation trees.
    open def ensureConstrCall(cls: ClassSymbol, parent: Tree, psym: Symbol)(using Context): Tree =
        """ Turn a parent type into a constructor call where needed. This is the case where
             - we are in a Scala class or module (not a Java class, nor a trait), and
               - the symbol is not `scala.AnyVal` (must extend `scala.Any` which doesn't have a constructor)
               - the parent symbol is a non-trait class, or
               - the parent symbol is a trait that takes at least one (explicit or implicit) parameter
                 and the parent symbol is directly extended by the current class (i.e. not
                 extended by the superclass).
        """
        if parent.isType and not cls.`is`(Trait) and not cls.`is`(JavaDefined) and psym.isClass and cls != defn.AnyValClass and not psym.`is`(JavaAnnotation) and (not psym.`is`(Trait) or psym.primaryConstructor.info.takesParams and not cls.superClass.isSubClass(psym)):
            typed(untpd.New(untpd.TypedSplice(parent), Nil))
        else: parent

    open def localDummy(cls: ClassSymbol, impl: untpd.Template)(using Context): Symbol =
        newLocalDummy(cls, impl.span)

    inline private def typedSelectors(selectors: List[untpd.ImportSelector])(using Context): List[untpd.ImportSelector] =
        selectors.mapConserve: sel =>
            if sel.bound.isEmpty: sel
            else:
                cpy.ImportSelector(sel)(sel.imported, sel.renamed, untpd.TypedSplice(typedType(sel.bound))).asInstanceOf[untpd.ImportSelector]

    open def typedImportQualifier(imp: untpd.Import, typd: (untpd.Tree, Type) => Tree)(using Context): Tree =
        if imp.expr == untpd.EmptyTree:
            assert(imp.selectors.length == 1, imp)
            val `from` = imp.selectors.head.imported

            sel =
                tryAlternatively(typedIdent(`from`, AnySelectionProto)):
                    typedIdent(cpy.Ident(`from`)(`from`.name.toTypeName), WildcardType)

            match sel.tpe:
            case TermRef(prefix: SingletonType, _): singleton(prefix).withSpan(`from`.span)
            case TypeRef(prefix: SingletonType, _): singleton(prefix).withSpan(`from`.span)
            case _:
                errorTree(
                    `from`,
                    em"Illegal import selector: {`from`}\n                |The selector is not a member of an object or package."
                )
        else: typd(imp.expr, AnySelectionProto)

    open def typedImport(imp: untpd.Import)(using Context): Tree =
        sym = retrieveSym(imp)
        expr1 = typedImportQualifier(imp, typedExpr(_, _)(using ctx.withOwner(sym)))
        checkLegalImportPath(expr1)
        selectors1 = typedSelectors(imp.selectors)
        checkImportSelectors(expr1.tpe, selectors1)
        untpd.languageImport(imp.expr).foreach(Feature.warnDeprecatedLanguageImports(_, imp.selectors))
        assignType(cpy.Import(imp)(expr1, selectors1), sym)

    open def typedExport(exp: untpd.Export)(using Context): Tree =
        match exp.expr.removeAttachment(TypedAhead):
        case Some(expr1):
            selectors1 = typedSelectors(exp.selectors)
            assignType(cpy.Export(exp)(expr1, selectors1))
        case _:
            errorTree(
                exp,
                em"exports are only allowed from objects and classes, they can not belong to local blocks"
            )

    open def typedPackageId(tree: untpd.Tree)(using Context): untpd.Tree =
        withMode(Mode.InPackageClauseName)(typedExpr(tree, AnySelectionProto))

    open def typedPackageDef(tree: untpd.PackageDef)(using Context): Tree =
        pid1 = typedPackageId(tree.pid)
        pkg = pid1.symbol
        match pid1:
        case (pid1: RefTree) if pkg.`is`(Package):
            if ctx.owner != defn.RootClass and ctx.owner != defn.EmptyPackageClass:  # valid top-level "package _root_"  # valid "package _root_" after parser's "package <empty>" wrapper
                checkNonRootName(pid1.name, pid1.span)
            inContext(ctx.packageContext(tree, pkg)):
                # If it exists, complete the class containing the top-level definitions
                # before typing any statement in the package to avoid cycles as in i13669.scala
                packageObjectName = desugar.packageObjectName(ctx.source)
                topLevelClassSymbol = pkg.moduleClass.info.decls.lookup(packageObjectName.moduleClassName)
                topLevelClassSymbol.ensureCompleted()
                # Force the `<src>$package` classes of the sibling files in this
                # package now to avoid cross-unit cycles as in #25894 / #26340:
                # otherwise the first lookup on this package (e.g. an import qualifier
                # at the top of this file) forces them during the import's completer,
                # and resolving their exports can chain back to the import itself.
                # This must cover both classpath (TASTy) siblings and sibling source
                # units recompiled in the same run (#26340): a top-level `export` in
                # any of them is the link that closes the cycle, so pre-resolving them
                # all through the regular member path breaks it. We skip any package
                # object that is already being completed to avoid forcing a cycle.
                if not pkg.isEffectiveRoot and pkg != defn.EmptyPackageVal:
                    match pkg.moduleClass.denot:
                    case (pcd: SymDenotations.PackageClassDenotation):
                        for pobj in pcd.packageObjs: if not pobj.symbol.isCompleting: pobj.symbol.ensureCompleted()
                    case _: ()
                var stats1 := typedStats(tree.stats, pkg.moduleClass)._1
                if (not ctx.isAfterTyper): stats1 := stats1 ++ typedBlockStats(MainProxies.proxies(stats1))._1
                cpy.PackageDef(tree)(pid1, stats1).withType(pkg.termRef).tap: _ =>
                    if not ctx.isAfterTyper and pkg != defn.EmptyPackageVal and not topLevelClassSymbol.info.decls.filter(sym => not sym.isConstructor and not sym.`is`(Synthetic)).isEmpty:
                        desugar.checkSimplePackageName(packageObjectName, tree.span, ctx.source, isPackageObject = True)
        case _:
            # Package will not exist if a duplicate type has already been entered, see `tests/neg/1708.scala`
            errorTree(
                tree,
                if pkg.exists: PackageNameAlreadyDefined(pkg) else: em"package {tree.pid.name} does not exist"
            )
    end typedPackageDef

    open def typedAnnotated(tree: untpd.Annotated, pt: Type)(using Context): Tree =
        var annotCtx := ctx.addMode(Mode.InAnnotation)
        if tree.annot.hasAttachment(untpd.RetainsAnnot): annotCtx := annotCtx.addMode(Mode.InCaptureSet)
        annot0 = typedExpr(tree.annot)(using annotCtx)
        annot1 = checkAnnotClass(annot0)
        annotCls = Annotations.annotClass(annot1)
        if annotCls == defn.NowarnAnnot: registerNowarn(annot1, tree)
        arg1 = typed(tree.arg, pt)
        if (ctx.mode `is` Mode.Type):
            cls = annot1.symbol.maybeOwner
            if Feature.ccEnabled and cls.isRetainsLike: CheckCaptures.checkWellformedRetains(arg1, annot1)
            if arg1.isType: assignType(cpy.Annotated(tree)(arg1, annot1), arg1, annot1)
            else:
                assert(ctx.reporter.errorsReported)
                TypeTree(UnspecifiedErrorType)
        else:
            arg2 =
                match arg1:
                case Typed(arg2, tpt: TypeTree):
                    match tpt.tpe:
                    case (_: AnnotatedType):
                        # Avoid creating a Typed tree for each type annotation that is added.
                        # Drop the outer Typed tree and use its type with the addition all annotation.
                        arg2
                    case _: arg1
                case _: arg1

            argType = if (arg1.isInstanceOf[Bind]): arg1.tpe.widen else: arg1.tpe.widenIfUnstable  # bound symbol is not accessible outside of Bind node
            annotatedTpt = TypeTree(AnnotatedType(argType, Annotation(annot1)))
            assignType(cpy.Typed(tree)(arg2, annotatedTpt), annotatedTpt)

    open def typedTypedSplice(tree: untpd.TypedSplice)(using Context): Tree =
        match tree.splice:
        case (tree1: TypeTree): tree1  # no change owner necessary here ...
        case (tree1: Ident): tree1  # ... or here, since these trees cannot contain bindings
        case tree1: if (ctx.owner `ne` tree.owner): tree1.changeOwner(tree.owner, ctx.owner) else: tree1

    override open def typedAsFunction(tree: untpd.PostfixOp, pt: Type)(using Context): Tree =
        migrate(super.typedAsFunction(tree, pt))

    #[protected]# open def infixOperandIsSingle(using Context): Boolean = False
    """ Is the operand of an infix operation always a single argument, even if it is a
        tuple `(a, b)`? In Scala it is not: `l op (a, b)` passes two arguments, unless all
        alternatives of `op` take one parameter. Overridden in MagicTyper.
    """

    open def typedInfixOp(tree: untpd.InfixOp, pt: Type)(using Context): Tree =
        """ Translate infix operation expression `l op r` to

              l.op(r)                 if `op` is left-associative
              { val x = l; r.op(x) }  if `op` is right-associative call-by-value and `l` is impure, and not in a quote pattern
              r.op(l)                 if `op` is right-associative call-by-name, or `l` is pure, or in a quote pattern

            Translate infix type    `l op r` to `op[l, r]`
            Translate infix pattern `l op r` to `op(l, r)`
        """
        val untpd.InfixOp(l, op, r) = tree

        result =
            if (ctx.mode.`is`(Mode.Type)):
                typedAppliedTypeTree:
                    if op.name == tpnme.throws and Feature.enabled(Feature.saferExceptions): desugar.throws(l, op, r)
                    else: cpy.AppliedTypeTree(tree)(op, l :: r :: Nil)
            else if (ctx.mode.`is`(Mode.Pattern)): typedUnApply(cpy.Apply(tree)(op, l :: r :: Nil), pt)
            else:
                app =
                    typedApply(
                        desugar.binop(l, op, r, singleOperand = infixOperandIsSingle).withAttachmentsFrom(tree),
                        pt
                    )

                if op.name.isRightAssocOperatorName and not ctx.mode.`is`(Mode.QuotedExprPattern):
                    defs = new mutable.ListBuffer[Tree]

                    def lift(app: Tree): Tree =
                        match (app: @unchecked):
                        case Apply(fn, args):
                            if (app.tpe.isError): app else: tpd.cpy.Apply(app)(fn, LiftImpure.liftArgs(defs, fn.tpe, args))
                        case Assign(lhs, rhs): tpd.cpy.Assign(app)(lhs, lift(rhs))
                        case Block(stats, expr): tpd.cpy.Block(app)(stats, lift(expr))

                    wrapDefs(defs, lift(app))
                else: app

        # issue 10383: we stripBlock because e.g. default arguments desugar to blocks during typing,
        # and the block itself doesn't have a symbol (because a Block isn't a ProxyTree),
        # but the last expression in the block does have the right symbol
        checkValidInfix(tree, stripBlock(result).symbol)
        result

    open def typedTuple(tree: untpd.Tuple, pt0: Type)(using Context): Tree =
        """ Translate tuples of all arities"""
        # For a named-tuple pattern, strip any nullability from the expected type
        # before desugaring. Under explicit nulls a selector type such as
        # `(a: A, b: B) | Null` (e.g. from a nullified Java generic) would hide the
        # named-tuple structure, so the named element patterns would fail to
        # resolve. A tuple pattern never matches `null`, so this is sound; the
        # `_: Null` case is still reported as inexhaustive at the match level.
        pt = if ctx.mode.`is`(Mode.Pattern) and hasNamedArg(tree.trees): pt0.stripNull() else: pt0
        tree1 = desugar.tuple(tree, pt).withAttachmentsFrom(tree)
        checkDeprecatedAssignmentSyntax(tree)
        if tree1 `ne` tree: typed(tree1, pt)
        else:
            arity = tree.trees.length

            pts =
                match pt.stripNamedTuple.tupleElementTypes:
                case Some(types) if types.size == arity: types
                case _: List.fill(arity)(defn.AnyType)

            elems =
                tree.trees.lazyZip(pts).map:
                    if ctx.mode.`is`(Mode.Type): typedType(_, _, mapPatternBounds = True) else: typed(_, _)

            if ctx.mode.`is`(Mode.Type):
                elems.foldRight(TypeTree(defn.EmptyTupleModule.termRef): Tree)((elemTpt, elemTpts) => AppliedTypeTree(TypeTree(defn.PairClass.typeRef), List(elemTpt, elemTpts))).withSpan:
                    tree.span
            else:
                tupleXXLobj = untpd.ref(defn.TupleXXLModule.termRef)
                app = untpd.cpy.Apply(tree)(tupleXXLobj, elems.map(untpd.TypedSplice(_))).withSpan(tree.span)
                app1 = typed(app, if ctx.mode.`is`(Mode.Pattern): pt else: defn.TupleXXLClass.typeRef)
                if ctx.mode.`is`(Mode.Pattern): app1
                else:
                    elemTpes =
                        elems.lazyZip(pts).map((elem, pt) => TypeComparer.widenInferred(elem.tpe, pt, Widen.Unions))

                    resTpe = TypeOps.nestedPairs(elemTpes)
                    app1.cast(resTpe)

    open def typedInterpolated(tree: untpd.InterpolatedString, pt: Type, locked: TypeVars)(using Context) =
        tree1 =
            if tree.id == nme.SPEC:
                segments1 = processSpec(tree.segments)
                if segments1.corresponds(tree.segments)(_ `eq` _): tree
                else: untpd.cpy.InterpolatedString(tree)(tree.id, segments1)
            else: tree

        typedDesugared(tree1, pt, locked)

    open def checkDeprecatedAssignmentSyntax(tree: untpd.Tuple | untpd.Parens)(using Context): Unit =
        """ Checks if `tree` is a named tuple with one element that could be
            interpreted as an assignment, such as `(x = 1)`. If so, issues a warning.
            However, only checks the Tuple case if we're not within a type,
            not only because that's not useful, but because it can lead to cyclic references while checking,
            e.g., `val foo: (f: String) = ... ; val f = foo.f`
        """
        assignmentArgs =
            match tree:
            case untpd.Tuple(List(NamedArg(name, value))) if not ctx.mode.`is`(Mode.Type):
                tmpCtx = ctx.fresh.setNewTyperState()
                typedAssign(untpd.Assign(untpd.Ident(name), value), WildcardType)(using tmpCtx)
                Option.unless(tmpCtx.reporter.hasErrors)((name, value))
            case untpd.Parens(Assign(ident: untpd.Ident, value)): Some((ident.name, value))
            case _: `None`

        assignmentArgs.foreach: (name, value) =>
            # If there are no errors typing the above, then the named tuple is
            # ambiguous and we issue a warning.
            report.migrationWarning(DeprecatedAssignmentSyntax(name, value), tree.srcPos)
            if MigrationVersion.AmbiguousNamedTupleSyntax.needsPatch:
                patch(tree.source, Span(tree.span.start, tree.span.start + 1), "{")
                patch(tree.source, Span(tree.span.end - 1, tree.span.end), "}")

    #[protected]# open def retrieveSym(tree: untpd.Tree)(using Context): Symbol =
        """ Retrieve symbol attached to given tree"""
        match tree.removeAttachment(SymOfTree):
        case Some(sym):
            sym.ensureCompleted()
            sym
        case none: NoSymbol

    #[protected]# open def localTyper(sym: Symbol): Typer = nestedTyper.remove(sym).get

    inline def typedUnadapted(initTree: untpd.Tree, pt: Type = WildcardType)(using Context): Tree =
        typedUnadapted(initTree, pt, ctx.typerState.ownedVars)

    open def typedUnadapted(initTree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
        """ Typecheck tree without adapting it, returning a typed tree.
            @param initTree    the untyped tree
            @param pt          the expected result type
            @param locked      the set of type variables of the current typer state that cannot be interpolated
                               at the present time
        """
        ctx.handleRecursive("typing", initTree, initTree):
            record("typedUnadapted")
            xtree = expanded(initTree)
            match xtree.removeAttachment(TypedAhead):
            case Some(ttree): ttree
            case none:
                def typedNamed(tree: untpd.NameTree, pt: Type)(using Context): Tree =
                    sym = retrieveSym(xtree)
                    match tree:
                    case (tree: untpd.Ident): typedIdent(tree, pt)
                    case (tree: untpd.Select): typedSelect(tree, pt)
                    case (tree: untpd.Bind): typedBind(tree, pt)
                    case (tree: untpd.ValDef):
                        if (tree.isEmpty): tpd.EmptyValDef else: typedValDef(tree, sym)(using ctx.localContext(tree, sym))
                    case (tree: untpd.DefDef):
                        typer1 = localTyper(sym)
                        typer1.typedDefDef(tree, sym)(using ctx.localContext(tree, sym).setTyper(typer1))
                    case (tree: untpd.TypeDef):
                        # separate method to keep dispatching method `typedNamed` short which might help the JIT
                        def typedTypeOrClassDef: Tree =
                            migrate(kindProjectorQMark(tree, sym))
                            if tree.isClassDef: typedClassDef(tree, sym.asClass)(using ctx.localContext(tree, sym))
                            else: typedTypeDef(tree, sym)(using ctx.localContext(tree, sym).setNewScope)

                        typedTypeOrClassDef
                    case (tree: untpd.Labeled): typedLabeled(tree)
                    case _: typedDesugared(tree, pt, locked)

                def typedUnnamed(tree: untpd.Tree): Tree =
                    match tree:
                    case (tree: untpd.Apply):
                        if (ctx.mode `is` Mode.Pattern): typedUnApply(tree, pt) else: typedApply(tree, pt)
                    case (tree: untpd.This): typedThis(tree)
                    case (tree: untpd.Number): typedNumber(tree, pt)
                    case (tree: untpd.Literal): typedLiteral(tree)
                    case (tree: untpd.New): typedNew(tree, pt)
                    case (tree: untpd.Typed): typedTyped(tree, pt)
                    case (tree: untpd.NamedArg): typedNamedArg(tree, pt)
                    case (tree: untpd.Assign): typedAssign(tree, pt)
                    case (tree: untpd.Block):
                        typedBlock(desugar.block(tree), pt)(using ctx.fresh.setNewScope.setTree(tree))
                    case (tree: untpd.If): typedIf(tree, pt)
                    case (tree: untpd.Function): typedFunction(tree, pt)
                    case (tree: untpd.PolyFunction): typedPolyFunction(tree, pt)
                    case (tree: untpd.Closure): typedClosure(tree, pt)
                    case (tree: untpd.Import): typedImport(tree)
                    case (tree: untpd.Export): typedExport(tree)
                    case (tree: untpd.Match): typedMatch(tree, pt)
                    case (tree: untpd.Return): typedReturn(tree)
                    case (tree: untpd.WhileDo): typedWhileDo(tree)
                    case (tree: untpd.Try): typedTry(tree, pt)
                    case (tree: untpd.Throw): typedThrow(tree)
                    case (tree: untpd.TypeApply): typedTypeApply(tree, pt)
                    case (tree: untpd.Super): typedSuper(tree, pt)
                    case (tree: untpd.SeqLiteral): typedSeqLiteral(tree, pt)
                    case (tree: untpd.Inlined): typedInlined(tree, pt)
                    case (tree: untpd.TypeTree): typedTypeTree(tree, pt)
                    case (tree: untpd.SingletonTypeTree): typedSingletonTypeTree(tree, pt)
                    case (tree: untpd.RefinedTypeTree): typedRefinedTypeTree(tree)
                    case (tree: untpd.AppliedTypeTree): typedAppliedTypeTree(tree)
                    case (tree: untpd.LambdaTypeTree):
                        typedLambdaTypeTree(tree)(using ctx.localContext(tree, NoSymbol).setNewScope)
                    case (tree: untpd.TermLambdaTypeTree):
                        typedTermLambdaTypeTree(tree)(using ctx.localContext(tree, NoSymbol).setNewScope)
                    case (tree: untpd.MatchTypeTree): typedMatchTypeTree(tree, pt)
                    case (tree: untpd.ByNameTypeTree): typedByNameTypeTree(tree)
                    case (tree: untpd.TypeBoundsTree): typedTypeBoundsTree(tree, pt)
                    case (tree: untpd.Alternative): typedAlternative(tree, pt)
                    case (tree: untpd.PackageDef): typedPackageDef(tree)
                    case (tree: untpd.Annotated): typedAnnotated(tree, pt)
                    case (tree: untpd.TypedSplice): typedTypedSplice(tree)
                    case (tree: untpd.UnApply): typedUnApply(tree, pt)
                    case (tree: untpd.Tuple): typedTuple(tree, pt)
                    case (tree: untpd.InLambdaTypeTree): typedInLambdaTypeTree(tree, pt)
                    case (tree: untpd.ContextBoundTypeTree): typedContextBoundTypeTree(tree)
                    case (tree: untpd.InfixOp): typedInfixOp(tree, pt)
                    case (tree: untpd.ParsedTry): typedTry(tree, pt)
                    case untpd.PostfixOp(qual, Ident(nme.WILDCARD)) as tree: typedAsFunction(tree, pt)
                    case untpd.EmptyTree: tpd.EmptyTree
                    case (tree: untpd.Quote): typedQuote(tree, pt)
                    case (tree: untpd.Splice): typedSplice(tree, pt)
                    case (tree: untpd.QuotePattern): typedQuotePattern(tree, pt)
                    case (tree: untpd.SplicePattern): typedSplicePattern(tree, pt)
                    case (tree: untpd.MacroTree):
                        report.error("Unexpected macro", tree.srcPos)
                        tpd.nullLiteral  # ill-formed code may reach here
                    case (tree: untpd.Hole): typedHole(tree, pt)
                    case (tree: untpd.Parens):
                        checkDeprecatedAssignmentSyntax(tree)
                        typedDesugared(tree, pt, locked)
                    case (tree: untpd.InterpolatedString): typedInterpolated(tree, pt, locked)
                    case _: typedDesugared(tree, pt, locked)

                def handleTypeError(ex: TypeError): Tree =
                    match ex:
                    case (ex: CyclicReference) if ctx.reporter.errorsReported and xtree.span.isZeroExtent and ex.isVal:
                        # Don't report a "recursive val ... needs type" if errors were reported
                        # previously and the span of the offending tree is empty. In this case,
                        # it's most likely that this is desugared code, and the error message would
                        # be redundant and confusing.
                        xtree.withType(ErrorType(ex.toMessage))
                    case _:
                        # Use focussed sourcePos since tree might be a large definition
                        # and a large error span would hide all errors in interior.
                        # TODO: Not clear that hiding is what we want, actually
                        errorTree(xtree, ex, xtree.srcPos.focus)

                try:
                    ifpt = defn.asContextFunctionType(pt)

                    result =
                        if:
                            ifpt.exists and not ctx.isAfterTyper and:
                                # ContextFunction0 is only used after ElimByName
                                arity = defn.functionArity(ifpt)
                                if arity == 0: report.error(em"context function types require at least one parameter", xtree.srcPos)
                                arity > 0
                            and xtree.isTerm and not untpd.isContextualClosure(xtree) and not ctx.mode.`is`(Mode.Pattern) and not xtree.isInstanceOf[SplicePattern]
                            and not ctx.isInlineContext
                        : makeContextualFunction(xtree, ifpt)
                        else:
                            match xtree:
                            case (xtree: untpd.NameTree): typedNamed(xtree, pt)
                            case xtree: typedUnnamed(xtree)

                    unsimplifiedType = result.tpe
                    simplify(result, pt, locked)
                    match result.tpe.stripTypeVar:
                    case (e: ErrorType) if not unsimplifiedType.isErroneous: errorTree(xtree, e.msg, xtree.srcPos)
                    case _: result
                except TypeError as ex: handleTypeError(ex)

    open def typedDesugared(tree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
        typedUnadapted(desugar(tree, pt), pt, locked)

    #[protected]# open def simplify(tree: Tree, pt: Type, locked: TypeVars)(using Context): {tree} =
        """ Interpolate and simplify the type of the given tree."""
        if not tree.denot.isOverloaded:  # wait with simplifying until method is fully applied  # ... unless tree is a definition
            #[ for overloaded trees: resolve overloading before simplifying ]# if not tree.tpe.widen.isInstanceOf[MethodOrPoly] or tree.isDef:
                interpolateTypeVars(tree, pt, locked)
                simplified = tree.tpe.simplified
                if not MatchType.thatReducesUsingGadt(tree.tpe): #[ needs a GADT cast. i15743 ]# tree.overwriteType(simplified)
        tree

    #[protected]# open def makeContextualFunction(tree: untpd.Tree, pt: Type)(using Context): Tree =
        val defn.FunctionOf(formals, _, True) = (pt.dropFunctionRefinement: @unchecked)

        paramNamesOrNil =
            match pt:
            case RefinedType(_, _, rinfo: MethodType): rinfo.paramNames
            case _: Nil

        # The getter of default parameters may reach here.
        # Given the code below
        #
        #     class Foo[A](run: A ?=> Int) {
        #        def foo[T](f: T ?=> Int = run) = ()
        #     }
        #
        # it desugars to
        #
        #     class Foo[A](run: A ?=> Int) {
        #        def foo$default$1[T] = run
        #        def foo[T](f: T ?=> Int = run) = ()
        #     }
        #
        # The expected type for checking `run` in `foo$default$1` is
        #
        #      <?> ?=> Int
        #
        # see tests/pos/i7778b.scala

        paramTypes =
            hasWildcard = formals.exists(_.existsPart(_.isInstanceOf[WildcardType], StopAt.Static))
            if hasWildcard: formals.map(_ => untpd.TypeTree())
            else: formals.map(formal => untpd.InferredTypeTree(formal.loBound))
            # about loBound, see tests/pos/i18649.scala

        ifun = desugar.makeContextualFunction(paramTypes, formals, paramNamesOrNil, tree, augmenting = True)
        typr.println(i"make contextual function {tree} / {pt} / {formals} ---> {ifun}")
        typedFunctionValue(ifun, pt).tap:
            case Block((m1: DefDef) :: _, _: Closure) as tree if ctx.settings.Whas.wrongArrow:
                match m1.rhs:
                case Block((m2: DefDef) :: _, _: Closure) if m1.paramss.lengthCompare(m2.paramss) == 0:
                    p1s = m1.symbol.info.asInstanceOf[MethodType].paramInfos
                    p2s = m2.symbol.info.asInstanceOf[MethodType].paramInfos
                    if p1s.corresponds(p2s)(_ =:= _):
                        report.warning(
                            em"Context function adapts a lambda with the same parameter types, possibly ?=> was intended.",
                            tree.srcPos
                        )
                case _: ()
            case _: ()

    open def typed(tree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
        """ Typecheck and adapt tree, returning a typed tree. Parameters as for `typedUnadapted`"""
        trace(i"typing {tree}, pt = {pt}", typr, show = True):
            record(s"typed {getClass}")
            record("typed total")
            if ctx.phase.isTyper: assertPositioned(tree)
            if tree.source != ctx.source and tree.source.exists:
                typed(tree, pt, locked)(using ctx.withSource(tree.source))
            else if ctx.run.nn.isCancelled: tree.withType(WildcardType)
            else: adapt(typedUnadapted(tree, pt, locked), pt, locked)

    open def typed(tree: untpd.Tree, pt: Type = WildcardType)(using Context): Tree =
        typed(tree, pt, ctx.typerState.ownedVars)

    open def typedTrees(trees: List[untpd.Tree])(using Context): List[Tree] =
        trees.mapconserve(typed(_))

    open def typedStats(stats: List[untpd.Tree], exprOwner: Symbol)(using Context): (List[Tree], Context) =
        buf = new mutable.ListBuffer[Tree]
        var enumContexts: SimpleIdentityMap[Symbol, Context] := SimpleIdentityMap.empty
        initialNotNullInfos = ctx.notNullInfos

        # A map from `enum` symbols to the contexts enclosing their definitions
        @tailrec def traverse(stats: List[untpd.Tree])(using Context): (List[Tree], Context) =
            match stats:
            case (imp: untpd.Import) :: rest:
                imp1 = typed(imp)
                buf += imp1
                traverse(rest)(using ctx.importContext(imp, imp1.symbol))
            case (mdef: untpd.DefTree) :: rest:
                match mdef.removeAttachment(ExpandedTree):
                case Some(xtree): traverse(xtree :: rest)
                case none:
                    newCtx =
                        if (ctx.owner.isTerm and adaptCreationContext(mdef)): ctx
                        else: ctx.withNotNullInfos(initialNotNullInfos)

                    match typed(mdef)(using newCtx):
                    case (mdef1: DefDef) if mdef1.symbol.`is`(Inline, butNot = Deferred) and not Inlines.bodyToInline(mdef1.symbol).isEmpty:
                        buf ++= inlineExpansion(mdef1)
                    # replace body with expansion, because it will be used as inlined body
                    # from separately compiled files - the original BodyAnnotation is not kept.
                    case (mdef1: TypeDef) if mdef1.symbol.`is`(Enum, butNot = Case):
                        enumContexts := enumContexts.updated(mdef1.symbol, ctx)
                        buf += mdef1
                    case EmptyTree: ()
                    # clashing synthetic case methods are converted to empty trees, drop them here
                    case mdef1: buf += mdef1
                    traverse(rest)
            case Thicket(stats) :: rest: traverse(stats ::: rest)
            case (stat: untpd.Export) :: rest:
                buf += typed(stat)
                buf ++= stat.attachmentOrElse(ExportForwarders, Nil)
                # no attachment can happen in case of cyclic references
                traverse(rest)
            case (stat: untpd.ExtMethods) :: rest:
                xtree = stat.removeAttachment(ExpandedTree).get
                traverse(xtree :: rest)
            case stat :: rest:
                stat1 = typed(stat)(using ctx.exprContext(stat, exprOwner))
                if not Linter.warnOnInterestingResultInStatement(stat1):
                    checkStatementPurity(stat1)(stat, exprOwner, isUnitExpr = False)
                buf += stat1
                traverse(rest)(using stat1.nullableContext)
            case nil: (buf.toList, ctx)

        def finalize(stat: Tree)(using Context): Tree =
            match stat:
            case (stat: TypeDef) if stat.symbol.`is`(Module):
                enumContext = enumContexts(stat.symbol.linkedClass)
                if enumContext != None: checkEnumCaseRefsLegal(stat, enumContext)
                match stat.removeAttachment(AttachedDeriver):
                case Some(deriver): deriver.finalize(stat)
                case `None`: stat
            case _: stat

        val (stats0, finalCtx) = traverse(stats)
        stats1 = stats0.mapConserve(finalize)
        if ctx.owner == exprOwner: checkNoTargetNameConflict(stats1)
        (stats1, finalCtx)

    open def adaptCreationContext(mdef: untpd.DefTree)(using Context): Boolean =
        """ Tries to adapt NotNullInfos from creation context to the DefTree,
            returns whether the adaption took place. An adaption only takes place if the
            DefTree has a symbol and it has not been completed (is not forward referenced).
        """
        # Keep preceding not null facts in the current context only if `mdef`
        # cannot be executed out-of-sequence.
        # We have to check the Completer of symbol befor typedValDef,
        # otherwise the symbol is already completed using creation context.
        match mdef.getAttachment(SymOfTree):
        case Some(sym):
            match sym.infoOrCompleter:
            case (completer: (_: Namer).Completer):
                if completer.creationContext.notNullInfos `ne` ctx.notNullInfos:
                    # The RHS of a val def should know about not null facts established
                    # in preceding statements (unless the DefTree is completed ahead of time,
                    # then it is impossible).
                    completer.setNotNullInfos(ctx.notNullInfos)
                True
            case _:
                # If it has been completed, then it must be because there is a forward reference
                # to the definition in the program. Hence, we don't Keep preceding not null facts
                # in the current context.
                False
        case _: False

    #[protected]# open def inlineExpansion(mdef: DefDef)(using Context): List[Tree] =
        """ Given an inline method `mdef`, the method rewritten so that its body
            uses accessors to access non-public members. Also, if the inline method
            is retained, add a method to record the retained version of the body.
            Overwritten in Retyper to return `mdef` unchanged.
        """
        tpd.cpy.DefDef(mdef)(rhs = Inlines.bodyToInline(mdef.symbol)) :: (if mdef.symbol.isRetainedInlineMethod: Inlines.bodyRetainer(mdef) :: Nil else: Nil)

    open def typedExpr(tree: untpd.Tree, pt: Type = WildcardType)(using Context): Tree =
        withoutMode(Mode.PatternOrTypeBits)(typed(tree, pt))

    open def typedType(tree: untpd.Tree, pt: Type = WildcardType, mapPatternBounds: Boolean = False)(using Context): Tree =
        tree1 = withMode(Mode.Type)(typed(tree, pt))
        if mapPatternBounds and ctx.mode.`is`(Mode.Pattern) and not ctx.isAfterTyper:
            match tree1:
            case (tree1: TypeBoundsTree):
                # Associate a pattern-bound type symbol with the wildcard.
                # The bounds of the type symbol can be constrained when comparing a pattern type
                # with an expected type in typedTyped. The type symbol and the defining Bind node
                # are eliminated once the enclosing pattern has been typechecked; see `indexPattern`
                # in `typedCase`.
                boundName = WildcardParamName.fresh().toTypeName
                wildcardSym = newPatternBoundSymbol(boundName, tree1.tpe & pt, tree.span)
                untpd.Bind(boundName, tree1).withType(wildcardSym.typeRef)
            case tree1: tree1
        else: tree1

    open def typedPattern(tree: untpd.Tree, selType: Type = WildcardType)(using Context): Tree =
        withMode(Mode.Pattern)(typed(tree, selType))

    open def isApplyProto(pt: Type)(using Context): Boolean =
        """ Is `pt` a prototype of an `apply` selection, or a parameterless function yielding one?"""
        match pt.revealIgnored:
        case (pt: SelectionProto): pt.name == nme.apply
        case (pt: FunProto): pt.args.isEmpty and isApplyProto(pt.resultType)
        case _: False

    open def tryInsertApplyOrImplicit(tree: Tree, pt: ProtoType, locked: TypeVars)(fallBack: => Tree)(using Context): Tree =
        """ Potentially add apply node or implicit conversions. Before trying either,
            if the function is applied to an empty parameter list (), we try

            0th strategy: If `tree` overrides a nullary method, mark the prototype
                          so that the argument is dropped and return `tree` itself.
                          (but do this at most once per tree).

            After that, two strategies are tried, and the first that is successful is picked.

            1st strategy: Try to insert `.apply` so that the result conforms to prototype `pt`.
                          This strategy is not tried if the prototype represents already
                          another `.apply` or `.apply()` selection.

            2nd strategy: If tree is a select `qual.name`, try to insert an implicit conversion
              around the qualifier part `qual` so that the result conforms to the expected type
              with wildcard result type.

            If neither of the strategies are successful, continues with the `apply` result
            if an apply insertion was tried and `tree` has an `apply` method, or continues
            with `fallBack` otherwise. `fallBack` is supposed to always give an error.
        """
        def isMethod(tree: Tree) =
            match tree.tpe:
            case (ref: TermRef): ref.denot.alternatives.forall(_.info.widen.isInstanceOf[MethodicType])
            case _: False

        var assumeApplyExists := False

        # if true, issue any errors about the apply instead of `fallBack`,
        # since they are more likely to be informative.

        def tryApply(using Context) =
            pt1 = pt.withContext(ctx)

            sel =
                typedSelect(untpd.Select(untpd.TypedSplice(tree), nme.apply), pt1).withAttachment(InsertedApply, ())

            if sel.tpe.isError:
                # assume the apply exists if qualifier has a hidden search failure of type
                # FailedExtension or NestedFailure
                match sel:
                case Select(qual, _):
                    assumeApplyExists :=
                        qual.getAttachment(Typer.HiddenSearchFailure).exists:
                            _.exists(_.reason.isInstanceOf[FailedExtension | NestedFailure])
                case _: ()
                sel
            else:
                assumeApplyExists := True
                try: adapt(simplify(sel, pt1, locked), pt1, locked)
                finally: sel.removeAttachment(InsertedApply)

        def tryImplicit(fallBack: => Tree) =
            tryInsertImplicitOnQualifier(tree, pt.withContext(ctx), locked).getOrElse(fallBack)

        if (ctx.mode.`is`(Mode.SynthesizeExtMethodReceiver)):
            # Suppress insertion of apply or implicit conversion on extension method receiver
            tree
        else:
            match pt:
            case FunProto(Nil, _) as pt if tree.symbol.allOverriddenSymbols.exists(_.info.isNullaryMethod) and not tree.hasAttachment(DroppedEmptyArgs):
                tree.putAttachment(DroppedEmptyArgs, ())
                pt.markAsDropped()
                tree
            case _:
                if isApplyProto(pt) or isMethod(tree) or isSyntheticApply(tree, onlyLast = True):
                    tryImplicit(fallBack)
                else:
                    tryEither(tryApply): (app, appState) =>
                        tryImplicit:
                            if assumeApplyExists:
                                appState.commit()
                                app
                            else: fallBack

    open def tryInsertImplicitOnQualifier(tree: Tree, pt: Type, locked: TypeVars)(using Context): Option[Tree] =
        """ If this tree is a select node `qual.name` (possibly applied to type variables)
            that does not conform to `pt`, try two mitigations:
             1. Instantiate any TypeVars in the widened type of `tree` with their lower bounds.
             2. Try to insert an implicit conversion `c` around `qual` so that
             `c(qual).name` conforms to `pt`.
        """
        trace(i"try insert impl on qualifier {tree} {pt}"):
            match tree:
            case Select(qual, name) as tree if name != nme.CONSTRUCTOR:
                if couldInstantiateTypeVar(qual.tpe.widen, applied = True): Some(adapt(tree, pt, locked))
                else:
                    selProto = SelectionProto(name, pt, NoViewsAllowed, privateOK = False, tree.nameSpan)
                    if selProto.isMatchedBy(qual.tpe, keepConstraint = False) or tree.hasAttachment(InsertedImplicitOnQualifier):
                        `None`
                    else:
                        tryEither:
                            tree1 = tryExtensionOrConversion(tree, pt, pt, qual, locked, NoViewsAllowed, inSelect = False)
                            if tree1.isEmpty: `None`
                            else:
                                tree1.putAttachment(InsertedImplicitOnQualifier, ())
                                Some(adapt(tree1, pt, locked))
                        .apply((_, _) => `None`)
            case TypeApply(fn, args) if args.forall(_.isInstanceOf[untpd.InferredTypeTree]):
                tryInsertImplicitOnQualifier(fn, pt, locked)
            case _: `None`

    open def tryExtensionOrConversion(tree: untpd.Select, pt: Type, mbrProto: Type, qual: Tree, locked: TypeVars, compat: Compatibility, inSelect: Boolean)(using Context): Tree =
        """ Given a selection `qual.name`, try to convert to an extension method
            application `name(qual)` or insert an implicit conversion `c(qual).name`.
            @return The converted tree, or `EmptyTree` is not successful.
        """
        def selectionProto =
            SelectionProto(tree.name, mbrProto, compat, privateOK = inSelect, tree.nameSpan)

        def tryExtension(using Context): Tree =
            altImports = new mutable.ListBuffer[TermRef]
            match findRef(tree.name, WildcardType, ExtensionMethod, EmptyFlags, qual.srcPos, altImports):
            case (ref: TermRef):
                def tryExtMethod(ref: TermRef)(using Context) =
                    refTree = withOriginalName(tpd.ref(ref).withSpan(tree.nameSpan), tree.name)
                    extMethodApply(untpd.TypedSplice(refTree), qual, pt)

                if altImports.isEmpty: tryExtMethod(ref)
                else:
                    # Try all possible imports and collect successes and failures
                    successes = new mutable.ListBuffer[(Tree, TyperState)]
                    failures = new mutable.ListBuffer[(Tree, TyperState)]
                    for alt in ref :: altImports.toList:
                        nestedCtx = ctx.fresh.setNewTyperState()
                        app = tryExtMethod(alt)(using nestedCtx)
                        (if nestedCtx.reporter.hasErrors: failures else: successes) += (app, nestedCtx.typerState)
                    typr.println(i"multiple extension methods, success: {successes.toList}, failure: {failures.toList}")

                    def pick(alt: (Tree, TyperState)): Tree =
                        val (app, ts) = alt
                        ts.commit()
                        app

                    match successes.toList:
                    case Nil: pick(failures.head)
                    case success :: Nil: pick(success)
                    case (expansion1, _) :: (expansion2, _) :: _:
                        report.error(AmbiguousExtensionMethod(tree, expansion1, expansion2), tree.srcPos)
                        expansion1
            case _: EmptyTree
        end tryExtension

        def nestedFailure(ex: TypeError) =
            rememberSearchFailure(
                qual,
                SearchFailure(qual.withType(NestedFailure(ex.toMessage, selectionProto)))
            )

        if qual.symbol.isNoValue: return EmptyTree
        # try an extension method in scope
        try:
            nestedCtx = ctx.fresh.setNewTyperState()
            app = tryExtension(using nestedCtx)
            if not app.isEmpty and not nestedCtx.reporter.hasErrors:
                nestedCtx.typerState.commit()
                return app
            errs = nestedCtx.reporter.allErrors
            remembered = #[ report AmbiguousReferences as priority, otherwise last error ]# (errs.filter(_.msg.isInstanceOf[AmbiguousReference]) ++ errs).take(1)
            for err in remembered:
                tree = if app.isEmpty: qual else: app
                rememberSearchFailure(
                    qual,
                    SearchFailure(tree.withType(FailedExtension(tree, selectionProto, err.msg)))
                )
        except TypeError as ex: nestedFailure(ex)
        # try an implicit conversion or given extension
        if ctx.mode.`is`(Mode.ImplicitsEnabled) and not tree.name.isConstructorName and qual.tpe.isValueType:
            try:
                selProto = selectionProto
                match trace(i"try insert impl on qualifier {tree} {pt}")(inferView(qual, selProto)):
                case SearchSuccess(found, _, _, isExtension):
                    if isExtension: return found
                    else:
                        checkImplicitConversionUseOK(found, selProto)
                        return withoutMode(Mode.ImplicitsEnabled)(typedSelectWithAdapt(tree, pt, found))
                case (failure: SearchFailure):
                    if failure.isAmbiguous:  # in a selection we will do the canDefineFurther afterwards
                        return:
                            if not inSelect and canDefineFurther(qual.tpe.widen):
                                tryExtensionOrConversion(tree, pt, mbrProto, qual, locked, compat, inSelect)
                            else: err.typeMismatch(qual, selProto, failure.reason.notes)
                    # TODO: report NotAMember instead, but need to be aware of failure
                    rememberSearchFailure(qual, failure)
            except TypeError as ex: nestedFailure(ex)
        EmptyTree
    end tryExtensionOrConversion

    open def adapt(tree: Tree, pt: Type, locked: TypeVars)(using Context): Tree =
        """ Perform the following adaptations of expression, pattern or type `tree` wrt to
            given prototype `pt`:
            (1) Resolve overloading
            (2) Apply parameterless functions
            (3) Apply polymorphic types to fresh instances of their type parameters and
                store these instances in context.undetparams,
                unless followed by explicit type application.
            (4) Do the following to unapplied methods used as values:
            (4.1) If the method has only implicit parameters pass implicit arguments
            (4.2) otherwise, if `pt` is a function type and method is not a constructor,
                  convert to function by eta-expansion,
            (4.3) otherwise, if the method is nullary with a result type compatible to `pt`
                  and it is not a constructor, apply it to ()
            otherwise issue an error
            (5) Convert constructors in a pattern as follows:
            (5.1) If constructor refers to a case class factory, set tree's type to the unique
                  instance of its primary constructor that is a subtype of the expected type.
            (5.2) If constructor refers to an extractor, convert to application of
                  unapply or unapplySeq method.

            (6) Convert all other types to TypeTree nodes.
            (7) When in TYPEmode but not FUNmode or HKmode, check that types are fully parameterized
                (7.1) In HKmode, higher-kinded types are allowed, but they must have the expected kind-arity
            (8) When in both EXPRmode and FUNmode, add apply method calls to values of object type.
            (9) If there are undetermined type variables and not POLYmode, infer expression instance
            Then, if tree's type is not a subtype of expected type, try the following adaptations:
            (10) If the expected type is Byte, Short or Char, and the expression
                is an integer fitting in the range of that type, convert it to that type.
            (11) Widen numeric literals to their expected type, if necessary
            (12) When in mode EXPRmode, convert E to { E; () } if expected type is scala.Unit.
            (13) When in mode EXPRmode, apply AnnotationChecker conversion if expected type is annotated.
            (14) When in mode EXPRmode, apply a view
            If all this fails, error
            Parameters as for `typedUnadapted`.
        """
        try:
            trace(i"adapting {tree} to {pt}", typr, show = True):
                record("adapt")
                adapt1(tree, pt, locked)
        except TypeError as ex: errorTree(tree, ex, tree.srcPos.focus)

    def adapt(tree: Tree, pt: Type)(using Context): Tree = adapt(tree, pt, ctx.typerState.ownedVars)

    private def adapt1(tree: Tree, pt: Type, locked: TypeVars)(using Context): Tree =
        assert(
            pt.exists and not pt.isInstanceOf[ExprType] or ctx.reporter.errorsReported,
            i"tree: {tree}, pt: {pt}"
        )
        def readapt(tree: Tree)(using Context) = adapt(tree, pt, locked)
        def readaptSimplified(tree: Tree)(using Context) = readapt(simplify(tree, pt, locked))

        def missingArgs(mt: MethodType) =
            ErrorReporting.missingArgs(tree, mt)
            tree.withType(mt.resultType)

        def adaptOverloaded(ref: TermRef) =
            # get all the alternatives
            altDenots =
                allDenots = ref.denot.alternatives
                if pt.isExtensionApplyProto: allDenots.filter(_.symbol.`is`(ExtensionMethod)) else: allDenots

            def altRef(alt: SingleDenotation) = TermRef(ref.prefix, ref.name, alt)
            alts = altDenots.map(altRef)
            typr.println(i"adapt overloaded {ref} with alternatives {altDenots `map` (_.info)}%\n\n %")

            def tryParameterless(error: => tpd.Tree): Tree =
                """ Search for an alternative that does not take parameters.
                    If there is one, return it, otherwise return the error tree.
                """
                match alts.filter(_.info.isParameterless):
                case alt :: Nil: readaptSimplified(tree.withType(alt))
                case _:
                    match altDenots.find(_.info.paramInfoss == ListOfNil):
                    case Some(alt): readaptSimplified(tree.withType(altRef(alt)))
                    case _: error

            match resolveOverloaded(alts, pt):
            case alt :: Nil: readaptSimplified(tree.withType(alt))
            case Nil:
                # If no alternative matches, there are still two ways to recover:
                #  1. If context is an application, try to insert an apply or implicit
                #  2. If context is not an application, pick an alternative that does
                #     not take parameters.
                def errorNoMatch = errorTree(tree, NoMatchingOverload(altDenots, pt))
                match pt:
                case (pt: FunOrPolyProto) if pt.applyKind != ApplyKind.Using:
                    # insert apply or convert qualifier, but only for a regular application
                    tryInsertApplyOrImplicit(tree, pt, locked)(errorNoMatch)
                case _: tryParameterless(errorNoMatch)
            case ambiAlts:
                # If there are ambiguous alternatives, and:
                # 1. the types aren't erroneous
                # 2. the expected type is not a function type
                # 3. there exists a parameterless alternative
                #
                # Then, pick the parameterless alternative. See tests/pos/i10715-*

                def errorAmbiguous =
                    """ Constructs an "ambiguous overload" error"""
                    remainingDenots = altDenots.filter(denot => ambiAlts.contains(altRef(denot)))

                    addendum =
                        if ambiAlts.exists(not _.symbol.exists):
                            i"|\n                  |\n                  |Note: Overloaded definitions introduced by refinements cannot be resolved"
                        else: ""

                    errorTree(tree, AmbiguousOverload(tree, remainingDenots, pt, addendum))

                match pt:
                case pt if tree.tpe.isErroneous or pt.isErroneous: tree.withType(UnspecifiedErrorType)
                case (_: FunProto): errorAmbiguous
                case _: tryParameterless(errorAmbiguous)
        end adaptOverloaded

        def adaptToArgs(wtp: Type, pt: FunProto): Tree =
            match wtp:
            case (wtp: MethodOrPoly):
                def methodStr = methPart(tree).symbol.showLocated
                if matchingApply(wtp, pt):
                    migrate(ImplicitToGiven.implicitParams(tree, wtp, pt))
                    migrate(contextBoundParams(tree, wtp, pt))
                    migrate(implicitParams(tree, wtp, pt))
                    if needsTupledDual(wtp, pt): adapt(tree, pt.tupledDual, locked) else: tree
                else if wtp.isContextualMethod: adaptNoArgs(wtp)
                else if (tree.symbol.isPrimaryConstructor and tree.symbol.info.firstParamTypes.isEmpty):
                    readapt(tree.appliedToNone)
                else: errorTree(tree, em"Missing arguments for {methodStr}")
                # insert arguments implicitly

                # insert () to primary constructors
            case _:
                if isAcceptedSpuriousApply(tree, pt.args): tree
                else:
                    tryInsertApplyOrImplicit(tree, pt, locked):
                        pos =
                            if pt.args.isEmpty: tree.srcPos
                            else:
                                union = tree.sourcePos.withSpan(tree.srcPos.span.union(pt.args.last.srcPos.span))
                                if union.exists and union.startLine != union.endLine: union else: tree.srcPos  # if multiline, show more context

                        errorTree(tree, MethodDoesNotTakeParameters(tree), pos)

        def adaptNoArgsImplicitMethod(wtp: MethodType): Tree =
            assert(wtp.isImplicitMethod)
            tvarsToInstantiate = tvarsInParams(tree, locked).distinct

            def instantiate(tp: Type): Unit =
                instantiateSelected(tp, tvarsToInstantiate)
                replaceSingletons(tp)

            wtp.paramInfos.foreach(instantiate)
            saved = ctx.typerState.snapshot()
            def dummyArg(tp: Type) = untpd.Ident(nme.???).withTypeUnchecked(tp)
            origCtx = ctx

            def addImplicitArgs(using Context) =
                def hasDefaultParams = methPart(tree).symbol.hasDefaultParams

                def findDefaultArgument(argIndex: Int): Tree =
                    def appPart(t: Tree): Tree =
                        match t:
                        case Block(_, expr): appPart(expr)
                        case Inlined(_, _, expr): appPart(expr)
                        case t: t

                    defaultArgument(appPart(tree), n = argIndex, testOnly = False)

                def implicitArgs(formals: List[Type], argIndex: Int, pt: Type): List[Tree] =
                    match formals:
                    case Nil: Nil
                    case formal :: formals1:
                        # If the implicit parameter list is dependent we must propagate inferred
                        # types through the remainder of the parameter list similarly to how it's
                        # done for non-implicit parameter lists in Applications#matchArgs#addTyped.
                        def inferArgsAfter(leading: Tree) =
                            formals2 =
                                if wtp.isParamDependent and leading.tpe.exists:
                                    formals1.mapconserve(f1 => safeSubstParam(f1, wtp.paramRefs(argIndex), leading.tpe))
                                else: formals1

                            implicitArgs(formals2, argIndex + 1, pt)

                        arg = inferImplicitArg(formal, tree.span.endPos)

                        lazy val defaultArg =
                            findDefaultArgument(argIndex).showing(
                                i"default argument: for {formal}, {tree}, {argIndex} = {result}",
                                typr
                            )

                        def argHasDefault = hasDefaultParams and not defaultArg.isEmpty

                        # Ambiguity could be decided by more constraints

                        # More context might constrain type variables which could make implicit scope larger.
                        # But in this case we should search with additional arguments typed only if there
                        # is no default argument.
                        def canProfitFromMoreConstraints =
                            not ctx.mode.`is`(Mode.ImplicitExploration)
                            and (arg.tpe.isInstanceOf[AmbiguousImplicits] or not isFullyDefined(formal, ForceDegree.none) and not argHasDefault)

                        # Try to constrain the result using `pt1`, but back out if a BadTyperStateAssertion
                        # is thrown. TODO Find out why the bad typer state arises and prevent it. The try-catch
                        # is a temporary hack to keep projects compiling that would fail otherwise due to
                        # searching more arguments to instantiate implicits (PR #23532). A failing project
                        # is described in issue #23609.
                        @nowarn("msg=unexpected behavior") def tryConstrainResult(pt: Type): Boolean =  # will go away once this workaround is unneeded
                            try: constrainResult(tree.symbol, wtp, pt)
                            except TyperState.BadTyperStateAssertion as ex: False

                        match arg.tpe:
                        case (failed: SearchFailureType) if canProfitFromMoreConstraints:
                            pt1 = pt.deepenProtoTrans
                            if (pt1 `ne` pt) and (pt1 `ne` sharpenedPt) and tryConstrainResult(pt1):
                                return implicitArgs(formals, argIndex, pt1)
                        case _: ()
                        match arg.tpe:
                        case (failed: AmbiguousImplicits): arg :: implicitArgs(formals1, argIndex + 1, pt)
                        case (failed: SearchFailureType):
                            if argHasDefault:
                                # This is tricky. On the one hand, we need the defaultArg to
                                # correctly type subsequent formal parameters in the same using
                                # clause in case there are parameter dependencies. On the other hand,
                                # we cannot simply use `defaultArg` as inferred argument since some parts
                                # of it might need lifting out. What we do instead is to use `defaultArg` for
                                # computing parameter-dependent formals but leave the original erroneous
                                # `arg` in place. We come back to this later in the code conditioned by
                                # `if propFail.exists` where we re-type the whole using clause with named
                                # arguments for all implicits that were found.
                                arg :: inferArgsAfter(defaultArg)
                            else:
                                # no need to search further, the adapt fails in any case
                                # the reason why we continue inferring arguments in case of an AmbiguousImplicits
                                # is that we need to know whether there are further errors.
                                # If there are none, we have to propagate the ambiguity to the caller.
                                arg :: formals1.map(dummyArg)
                        case _: arg :: inferArgsAfter(arg)
                end implicitArgs

                # Pick a failure type to propagate, if any.
                # Prefer other errors over ambiguities. If nested in outer searches a missing
                # implicit can be healed by simply dropping this alternative and trying something
                # else. But an ambiguity is sticky and propagates outwards. If we have both
                # a missing implicit on one argument and an ambiguity on another the whole
                # branch should be classified as a missing implicit.
                def propagatedFailure(args: List[Tree]): Type =
                    match args:
                    case arg :: args:
                        match arg.tpe:
                        case (ambi: AmbiguousImplicits):
                            match propagatedFailure(args):
                            case NoType | (_: AmbiguousImplicits): ambi
                            case failed: failed
                        case (failed: SearchFailureType): failed
                        case _: propagatedFailure(args)
                    case Nil: NoType

                def issueErrors(fun: Tree, args: List[Tree], failureType: Type): Tree =
                    """ Reports errors for arguments that have a `SearchFailureType`."""
                    # If there are several arguments, some arguments might already
                    # have influenced the context, binding variables, but later ones
                    # might fail. In that case the constraint and instantiated variables
                    # need to be reset.
                    ctx.typerState.resetTo(saved)

                    errorType =
                        match failureType:
                        case (ai: AmbiguousImplicits): ai.asNested
                        case tp: tp

                    untpd.Apply(fun, args).withType(errorType).tap: app =>
                        wtp.paramNames.lazyZip(wtp.paramInfos).lazyZip(args).foreach: (paramName, formal, arg) =>
                            match arg.tpe:
                            case (failure: SearchFailureType):
                                methodStr = err.refStr(methPart(fun).tpe)
                                paramStr = implicitParamString(paramName, methodStr, fun)
                                paramSym = fun.symbol.paramSymss.flatten.find(_.name == paramName)
                                paramSymWithMethodCallTree = paramSym.map((_, app))
                                msg = missingArgMsg(arg, formal, paramStr, paramSymWithMethodCallTree)
                                report.error(msg, tree.srcPos.endPos)
                            case _: ()

                args = implicitArgs(wtp.paramInfos, 0, pt)
                failureType = propagatedFailure(args)
                if failureType.exists:
                    # If method has default params, fall back to regular application
                    # where all inferred implicits are passed as named args.
                    if hasDefaultParams and not failureType.isInstanceOf[AmbiguousImplicits]:
                        # Only keep the arguments that don't have an error type, or that
                        # have an `AmbiguousImplicits` error type. The latter ensures that a
                        # default argument can't override an ambiguous implicit. See tests
                        # `given-ambiguous-default*` and `19414*`.
                        namedArgs =
                            wtp.paramNames.lazyZip(args).collect:
                                case (pname, arg) if not arg.tpe.isError or arg.tpe.isInstanceOf[AmbiguousImplicits]: untpd.NamedArg(pname, untpd.TypedSplice(arg))
                            .toList

                        usingDefaultArgs =
                            wtp.paramNames.zipWithIndex.exists: (n, i) =>
                                not namedArgs.exists(_.name == n) and not findDefaultArgument(i).isEmpty

                        if not usingDefaultArgs: issueErrors(tree, args, failureType)
                        else:
                            app = cpy.Apply(tree)(untpd.TypedSplice(tree), namedArgs)
                            # avoid warning if method is old-style implicit that context bounds will be contextual
                            # also required for correctly reporting implicit not found
                            app.setApplyKind(ApplyKind.Using)
                            typr.println(i"try with default implicit args {app}")
                            # If the retyped tree still has an error type and is an `Apply`
                            # node, we can report the errors for each argument nicely.
                            # Otherwise, we don't report anything here.
                            match typed(app, pt, locked):
                            case Apply(tree, args) as retyped if retyped.tpe.isError:
                                match propagatedFailure(args):
                                case (sft: SearchFailureType): issueErrors(tree, args, sft)
                                case _: issueErrors(tree, args, retyped.tpe)
                            case retyped: retyped
                    else: issueErrors(tree, args, failureType)
                else:
                    inContext(origCtx):
                        # Reset context in case it was set to a supercall context before.
                        # otherwise the invariant for taking another this or super call context is not met.
                        # Test case is i20483.scala
                        cpy =
                            match tree:
                            case (tree: Block): tpd.Block(tree.stats, tpd.Apply(tree.expr, args))
                            case (tree: NamedArg): tpd.NamedArg(tree.name, tpd.Apply(tree.arg, args))
                            case _: tpd.Apply(tree, args)

                        readaptSimplified(cpy)
            end addImplicitArgs

            match pt.revealIgnored:
            case (pt: FunProto) if pt.applyKind == ApplyKind.Using:
                # We can end up here if extension methods are called with explicit given arguments.
                # See for instance #7119.
                tree
            case _: addImplicitArgs(using argCtx(tree))

        def adaptNoArgsUnappliedMethod(wtp: MethodType, functionExpected: Boolean, arity: Int): Tree =
            """ A synthetic apply should be eta-expanded if it is the apply of an implicit function
                class, and the expected type is a function type. This rule is needed so we can pass
                an implicit function to a regular function type. So the following is OK

                   val f: implicit A => B  =  ???
                   val g: A => B = f

                and the last line expands to

                   val g: A => B  =  (x$0: A) => f.apply(x$0)

                One could be tempted not to eta expand the rhs, but that would violate the invariant
                that expressions of implicit function types are always implicit closures, which is
                exploited by ShortcutImplicits.

                On the other hand, the following would give an error if there is no implicit
                instance of A available.

                   val x: AnyRef = f

                That's intentional, we want to fail here, otherwise some unsuccessful implicit searches
                would go undetected.

                Examples for these cases are found in run/implicitFuns.scala and neg/i2006.scala.
            """
            def isAutoApplied(sym: Symbol): Boolean =
                """ Is reference to this symbol `f` automatically expanded to `f()`?"""
                lazy val msg = MissingEmptyArgumentList(sym.show, tree)
                def applyAction(): Unit = msg.actions.headOption.foreach(Rewrites.applyAction)

                def warnScala2(): Unit =
                    if:
                        var isScala2 := sym.owner.`is`(Scala2x)

                        isJavaEtc =
                            sym.allOverriddenSymbols.exists: m =>
                                if m.owner.`is`(Scala2x): isScala2 := True
                                m.`is`(JavaDefined) or m == defn.Object_clone or m.owner == defn.AnyClass

                        isScala2 and not isJavaEtc
                    :
                        report.warning(msg, tree.srcPos)
                        applyAction()

                sym.isConstructor or sym.matchNullaryLoosely.tap(if _: warnScala2())
                or Feature.warnOnMigration(msg, tree.srcPos, version = `3.0`).tap(if _: applyAction())
            end isAutoApplied

            def ptWithoutRedundantApply: Type =
                """ If this is a selection prototype of the form `.apply(...): R`, return the nested
                    function prototype `(...)R`. Otherwise `pt`.
                """
                match pt.revealIgnored:
                case SelectionProto(nme.apply, mpt, _, _, _):
                    match mpt.revealIgnored:
                    case (fpt: FunProto): fpt
                    case _: pt
                case _: pt

            # Reasons NOT to eta expand:
            #  - we reference a constructor
            #  - we reference an inline implicit def (see #19862)
            #  - we are in a pattern
            #  - the current tree is a synthetic apply which is not expandable (eta-expasion would simply undo that)
            if arity >= 0 and not tree.symbol.isConstructor and not tree.symbol.isAllOf(InlineImplicitMethod) and not ctx.mode.`is`(Mode.Pattern) and not (isSyntheticApply(tree, onlyLast = False) and not functionExpected):
                pt1 = ptWithoutRedundantApply
                if pt1 `ne` pt:
                    # Ignore `.apply` in `m.apply(...)`; it will later be simplified in typedSelect to `m(...)`
                    adapt1(tree, pt1, locked)
                else:
                    if (not defn.isFunctionNType(pt)):
                        match pt:
                        case SAMType(_, samParent) if not pt1.classSymbol.hasAnnotation(defn.FunctionalInterfaceAnnot):
                            report.warning(
                                em"{tree.symbol} is eta-expanded even though {samParent} does not have the @FunctionalInterface annotation.",
                                tree.srcPos
                            )
                        case _: ()
                    simplify(typed(etaExpand(tree, wtp, arity), pt), pt, locked)
            else if (wtp.paramInfos.isEmpty and isAutoApplied(tree.symbol)):
                readaptSimplified(tpd.Apply(tree, Nil))
            else if (wtp.isImplicitMethod): err.typeMismatch(tree, pt)
            else: missingArgs(wtp)

        def adaptNoArgsOther(wtp: Type, functionExpected: Boolean): Tree =
            implicitFun = defn.isContextFunctionType(wtp) and not untpd.isContextualClosure(tree)

            def caseCompanion =
                functionExpected and tree.symbol.`is`(Module) and tree.symbol.companionClass.`is`(Case) and not tree.tpe.baseClasses.exists(defn.isFunctionClass) and:
                    report.warning(
                        "The method `apply` is inserted. The auto insertion will be deprecated, please write `" + tree.show + ".apply` explicitly.",
                        tree.sourcePos
                    )
                    True

            if (implicitFun or caseCompanion) and not isApplyProto(pt) and pt != SingletonTypeProto and pt != LhsProto and not ctx.mode.`is`(Mode.Pattern) and not tree.isInstanceOf[SplicePattern] and not ctx.isAfterTyper and not ctx.isInlineContext:
                typr.println(i"insert apply on implicit {tree}")
                sel = untpd.Select(untpd.TypedSplice(tree), nme.apply).withAttachment(InsertedApply, ())
                try: typed(sel, pt, locked)
                finally: sel.removeAttachment(InsertedApply)
            else if ctx.mode `is` Mode.Pattern: checkEqualityEvidence(tree, pt)
            else:
                meth = methPart(tree).symbol
                if meth.isAllOf(DeferredInline) and not Inlines.inInlineMethod:
                    errorTree(tree, em"Deferred inline {meth.showLocated} cannot be invoked")
                else if Inlines.needsInlining(tree):
                    tree.tpe <:< wildApprox(pt)
                    errorCount = ctx.reporter.errorCount
                    inlined = Inlines.inlineCall(tree)
                    if ((inlined `ne` tree) and errorCount == ctx.reporter.errorCount): readaptSimplified(inlined)
                    else: inlined
                else if (tree.symbol.isScala2Macro and tree.symbol != defn.StringContext_raw and tree.symbol != defn.StringContext_f and tree.symbol != defn.StringContext_s):
                    if (ctx.settings.XignoreScala2Macros.value):
                        # `raw`, `f` and `s` are eliminated by the StringInterpolatorOpt phase

                        report.warning(
                            "Scala 2 macro cannot be used in Scala 3, this call will crash at runtime. See https://docs.scala-lang.org/scala3/reference/dropped-features/macros.html",
                            tree.srcPos.startPos
                        )
                        Throw(New(defn.MatchErrorClass.typeRef, Literal(Constant(s"Reached unexpanded Scala 2 macro call to {tree.symbol.showFullName} compiled with -Xignore-scala2-macros.")) :: Nil)).withType(tree.tpe).withSpan:
                            tree.span
                    else:
                        report.error(
                            em"Scala 2 macro cannot be used in Scala 3. See https://docs.scala-lang.org/scala3/reference/dropped-features/macros.html\n                  |To turn this error into a warning, pass -Xignore-scala2-macros to the compiler",
                            tree.srcPos.startPos
                        )
                        tree
                else:
                    match TypeComparer.testSubType(tree.tpe.widenExpr, pt):
                    case CompareResult.Fail(notes):
                        match wtp:
                        case (wtp: MethodType): missingArgs(wtp)
                        case _:
                            typr.println(i"adapt to subtype {tree.tpe} !<:< {pt}")
                            #typr.println(TypeComparer.explained(tree.tpe <:< pt))
                            adaptToSubType(wtp, notes)
                    case CompareResult.OKwithGADTUsed if:
                        pt.isValueType and not:
                            inContext(ctx.fresh.setGadtState(GadtState(GadtConstraint.empty))):
                                res = (tree.tpe.widenExpr `frozen_<:<` pt)
                                if res:
                                    # we overshot; a cast is not needed, after all.
                                    gadts.println(i"unnecessary GADTused for {tree}: {tree.tpe.widenExpr} vs {pt} in {ctx.source}")
                                res
                    : insertGadtCast(tree, wtp, pt)
                    case CompareResult.OKwithOpaquesUsed if not tree.tpe.frozen_<:<(pt)(using ctx.withOwner(defn.RootClass)):
                        # guard to avoid extra Typed trees, eg. from testSubType(O.T, O.T) which returns OKwithOpaquesUsed
                        Typed(tree, TypeTree(pt)).withAttachment(InsertedTyped, ())
                    case _:
                        #typr.println(i"OK ${tree.tpe}\n${TypeComparer.explained(_.isSubType(tree.tpe, pt))}") // uncomment for unexpected successes
                        tree

        # Follow proxies and approximate type paramrefs by their upper bound
        # in the current constraint in order to figure out robustly
        # whether an expected type is some sort of function type.
        def underlyingApplied(tp: Type): Type =
            match tp.stripTypeVar:
            case (tp: RefinedType): tp
            case (tp: AppliedType): tp
            case (tp: TypeParamRef): underlyingApplied(TypeComparer.bounds(tp).hi)
            case (tp: TypeProxy): underlyingApplied(tp.superType)
            case _: tp

        # If the expected type is a selection of an extension method, deepen it
        # to also propagate the argument type (which is the receiver we have
        # typechecked already). This is needed for i8311.scala. Doing so
        # for all expected types does not work since it would block the case
        # where we have an argument that must be converted with another
        # implicit conversion to the receiver type.
        def sharpenedPt =
            match pt:
            case (pt: SelectionProto) if pt.memberProto.revealIgnored.isExtensionApplyProto: pt.deepenProto
            case _: pt

        def adaptNoArgs(wtp: Type): Tree =
            ptNorm = underlyingApplied(pt)
            def functionExpected = defn.isFunctionNType(ptNorm)

            def needsEta =
                match pt.revealIgnored:
                case (_: SingletonType) | (_: FunOrPolyProto): False
                case _: True

            var resMatch: Boolean := False
            match wtp:
            case (wtp: ExprType): readaptSimplified(tree.withType(wtp.resultType))
            case (wtp: MethodType) if:
                wtp.isImplicitMethod and:
                    local:
                        resMatch := constrainResult(tree.symbol, wtp, sharpenedPt)
                        resMatch
                    or not functionExpected
                and not ctx.mode.`is`(Mode.InQuotePatternHoasArgs)
            :
                if (resMatch or ctx.mode.`is`(Mode.ImplicitsEnabled)): adaptNoArgsImplicitMethod(wtp)
                else:
                    # Don't proceed with implicit search if result type cannot match - the search
                    # will likely be under-constrained, which means that an unbounded number of alternatives
                    # is tried. See strawman-contrib MapDecoratorTest.scala for an example where this happens.
                    err.typeMismatch(tree, pt)
            case (wtp: MethodType) if needsEta:
                funExpected = functionExpected

                arity =
                    if funExpected:
                        if not isFullyDefined(pt, ForceDegree.none) and isFullyDefined(wtp, ForceDegree.none):
                            # if method type is fully defined, but expected type is not,
                            # prioritize method parameter types as parameter types of the eta-expanded closure
                            0
                        else: defn.functionArity(ptNorm)
                    else:
                        nparams = wtp.paramInfos.length
                        if nparams > 1 or nparams == 1 and not wtp.isVarArgsMethod or pt.eq(AnyFunctionProto): nparams
                        else: -1
                        # no eta expansion in this case

                adaptNoArgsUnappliedMethod(wtp, funExpected, arity)
            case _: adaptNoArgsOther(wtp, functionExpected)

        def adaptConstant(tree: Tree, tpe: ConstantType): Tree =
            """ Adapt an expression of constant type to a different constant type `tpe`."""
            def lit = Literal(tpe.value).withSpan(tree.span).withAttachment(AdaptedTree, tree)
            match tree:
            case Literal(c): lit
            case Block(stats, expr) as tree: tpd.cpy.Block(tree)(stats, adaptConstant(expr, tpe))
            case tree: if isIdempotentExpr(tree): lit else: Block(tree :: Nil, lit)  # See discussion in phase FirstTransform why we demand isIdempotentExpr

        def toSAM(tree: Tree, samParent: Type): Tree =
            match tree:
            case (tree: Block): tpd.cpy.Block(tree)(tree.stats, toSAM(tree.expr, samParent))
            case (tree: Closure): cpy.Closure(tree)(tpt = TypeTree(samParent)).withType(samParent)

        def adaptToSubType(wtp: Type, cmpNotes: List[Message.Note] = Nil): Tree =
            # try converting a constant to the target type
            match tree.tpe.widenTermRefExpr.normalized:
            case ConstantType(x):
                converted = x.convertTo(pt)
                if converted != None and (converted `ne` x):
                    cls = pt.classSymbol
                    if x.tag == IntTag and cls == defn.FloatClass and x.intValue.toFloat.toInt != x.intValue or x.tag == LongTag and cls == defn.FloatClass and x.longValue.toFloat.toLong != x.longValue or x.tag == LongTag and cls == defn.DoubleClass and x.longValue.toDouble.toLong != x.longValue:
                        report.warning(LossyWideningConstantConversion(x.tpe, pt), tree.srcPos)
                    return readapt(adaptConstant(tree, ConstantType(converted)))
            case _: ()
            captured = captureWildcardsCompat(wtp, pt)
            if (captured `ne` wtp): return readapt(tree.cast(captured))
            # drop type if prototype is Unit
            if pt.isRef(defn.UnitClass):
                # local adaptation makes sure every adapted tree conforms to its pt
                # so will take the code path that decides on inlining
                tree1 = adapt(tree, WildcardType, locked)
                checkStatementPurity(tree1)(tree, ctx.owner, isUnitExpr = True)
                checkValueDiscard(tree)
                return tpd.Block(tree1 :: Nil, unitLiteral)
            # convert function literal to SAM closure
            match tree:
            case blockEndingInClosure(Nil, Ident(nme.ANON_FUN) as id, _) if defn.isFunctionNType(wtp) and not defn.isFunctionNType(pt):
                match pt:
                case SAMType(samMeth, samParent) if wtp <:< samMeth.toFunctionType(isJava = samParent.classSymbol.`is`(JavaDefined)):
                    # was ... && isFullyDefined(pt, ForceDegree.flipBottom)
                    # but this prevents case blocks from implementing polymorphic partial functions,
                    # since we do not know the result parameter a priori. Have to wait until the
                    # body is typechecked.
                    # Note: Need to come back to this when we clean up SAMs/PartialFunctions
                    # These conditions would most likely be affected by a precise spec.
                    return toSAM(tree, samParent)
                case _: ()
            case _: ()
            # try an Any -> Matchable conversion
            if pt.isMatchableBound and not wtp.derivesFrom(defn.MatchableClass):
                checkMatchable(wtp, tree.srcPos, pattern = False)
                target = AndType(tree.tpe.widenExpr, defn.MatchableType)
                if target <:< pt: return readapt(tree.cast(target))
            # if unsafeNulls is enabled, try to strip nulls from Java function calls
            if Nullables.unsafeNullsEnabled:
                match tree:
                case (_: Apply) | (_: Select) if tree.symbol.`is`(JavaDefined):
                    match wtp:
                    case OrNull(wtp1): return readapt(tree.cast(wtp1))
                    case _: ()
                case _: ()

            def recover(failure: SearchFailureType) =
                if canDefineFurther(wtp) or canDefineFurther(pt): readapt(tree)
                else:
                    tree1 = healAdapt(tree, pt)
                    if tree1 `ne` tree: readapt(tree1) else: err.typeMismatch(tree, pt, cmpNotes ++ failure.notes)

            match pt:
            case (_: SelectionProto): tree  # adaptations for selections are handled in typedSelect
            case _ if ctx.mode.`is`(Mode.ImplicitsEnabled) and tree.tpe.isValueType:  # under Magic, we won't have implicit conversions to top types
                if tree.tpe.isNamedTupleType and pt.derivesFrom(defn.TupleClass):
                    readapt(typed(untpd.Select(untpd.TypedSplice(tree), nme.toTuple)))
                else if (pt.isRef(defn.AnyValClass, skipRefined = False) or pt.isRef(defn.ObjectClass, skipRefined = False)) and not ctx.compilationUnit.isMagic:
                    recover(TooUnspecific(pt))
                else:
                    match inferView(tree, pt):
                    case SearchSuccess(found, _, _, isExtension):
                        if isExtension: found
                        else if checkImplicitConversionUseOK(found, pt): withoutMode(Mode.ImplicitsEnabled)(readapt(found))
                        else: recover(NoMatchingImplicits)
                    case (failure: SearchFailure):
                        if (pt.isInstanceOf[ProtoType] and not failure.isAmbiguous):
                            # don't report the failure but return the tree unchanged. This
                            # will cause a failure at the next level out, which usually gives
                            # a better error message. To compensate, store the encountered failure
                            # as an attachment, so that it can be reported later as an addendum.
                            rememberSearchFailure(tree, failure)
                            tree
                        else: recover(failure.reason)
            case _: recover(NoMatchingImplicits)
        end adaptToSubType

        def adaptType(tp: Type): Tree =
            tree1 =
                if (pt `eq` AnyTypeConstructorProto) or tp.typeParamSymbols.isEmpty: tree
                else if (ctx.isJava):
                    # Cook raw type
                    typeArgs = tp.typeParams.map(Function.const(TypeBounds.empty))
                    tree1 = AppliedTypeTree(tree, typeArgs.map(TypeTree(_)))
                    tp1 = AppliedType(tree.tpe, typeArgs)
                    tree1.withType(tp1)
                else:
                    # Eta-expand higher-kinded type
                    tp1 = tree.tpe.etaExpand
                    tree.withType(tp1)

            if (ctx.mode.`is`(Mode.Pattern) or ctx.mode.isQuotedPattern or tree1.tpe <:< pt): tree1
            else: err.typeMismatch(tree1, pt)

        def ensureReported(tp: Type) =
            """ If tree has an error type but no errors are reported yet, issue
                the error message stored in the type.
                One way this can happen is if implicit search causes symbols and types
                to be completed. The types are stored by `typedAhead` so that they can be
                retrieved later and thus avoid duplication of typechecking work.
                But if the implicit search causing the `typedAhead` fails locally but
                another alternative succeeds we can be left with an ErrorType in the
                tree that went unreported. A scenario where this happens is i1802.scala.
            """
            match tp:
            case (err: PreviousErrorType) if ctx.usedBestEffortTasty: ()  # do nothing if error was already reported in previous compilation
            case (err: ErrorType) if not ctx.reporter.errorsReported: report.error(err.msg, tree.srcPos)
            case _: ()

        def newExpr(tree: Tree): Tree =
            """ If `tree` is a constructor proxy reference, convert it to a `new` expression;
                check if it is a reference to an exported type/companion pair;
                otherwise return EmptyTree.
            """
            ctorResultType = applyProxyResultType(tree)
            if not ctorResultType.exists: return EmptyTree
            qual = qualifier(tree)

            tpt =
                match qual:
                case Ident(name): cpy.Ident(qual)(name.toTypeName)
                case Select(pre, name): cpy.Select(qual)(pre, name.toTypeName)
                case (qual: This) if qual.symbol.`is`(ModuleClass):
                    cpy.Ident(qual)(qual.symbol.name.sourceModuleName.toTypeName)
                case _: errorTree(tree, em"cannot convert from {tree} to an instance creation expression")

            tycon =
                exported =
                    if qual.symbol.isAllOf(SyntheticMethod | Exported):
                        qual.symbol.owner.info.memberBasedOnFlags(qual.symbol.name.toTypeName, required = Exported)
                    else: NoDenotation

                if exported.exists:
                    match qual.tpe:
                    case (tp: NamedType): exported.symbol.typeRef.asSeenFrom(tp.prefix, exported.symbol.owner)
                    case _: exported.symbol.typeRef
                else: ctorResultType.underlyingClassRef(refinementOK = Feature.enabled(modularity))

            typed(untpd.Select(untpd.New(untpd.TypedSplice(tpt.withType(tycon))), nme.CONSTRUCTOR), pt).showing(
                i"convert creator {tree} -> {result}",
                typr
            )

        def applyProxyResultType(tree: Tree): Type =
            """ If `tree` is a constructor proxy reference, return the type it constructs,
                otherwise return NoType.
            """
            match tree:
            case Select(_, nme.apply):
                # can't use tree.symbol and tree.tpe.widen.finalResultType, because when overloaded
                # tree.symbol is NoSymbol (via MultiDenotation.symbol) and tree.tpe won't widen.
                match tree.denot.altsWith(_.isAllOf(ApplyProxyFlags)):
                case denot :: _:
                    # any of the constructors will do, in order to get the result type, so using the first one
                    denot.info.widen.finalResultType
                case _: NoType
            case _: NoType

        # begin adapt1
        match tree:
        case (_: MemberDef) | (_: PackageDef) | (_: Import) | (_: WithoutTypeOrPos[_]) | (_: Closure): tree
        case _:
            match tree.tpe.widen:
            case (tp: FlexType):
                ensureReported(tp)
                tree
            case (ref: TermRef):
                match pt:
                case (pt: FunProto) if needsTupledDual(ref, pt) and Feature.autoTuplingEnabled:
                    adapt(tree, pt.tupledDual, locked)
                case _: newExpr(tree).orElse(adaptOverloaded(ref))
            case (poly: PolyType) if not (ctx.mode `is` Mode.Type) and dummyTreeOfType.unapply(tree).isEmpty:
                # If we are in a conversion from a TermRef with polymorphic underlying
                # type, give up. In this case the typed `null` literal cannot be instantiated.
                # Test case was but i18695.scala, but it got fixed by a different tweak in #18719.
                # We leave test for this condition in as a defensive measure in case
                # it arises somewhere else.
                newExpr(tree).orElse:
                    if pt.isInstanceOf[PolyProto]: tree
                    else:
                        var typeArgs :=
                            match tree:
                            case Select(qual, nme.CONSTRUCTOR): qual.tpe.widenDealias.argTypesLo.map(TypeTree(_))
                            case _: Nil

                        if typeArgs.isEmpty:
                            poly1 =
                                match tree:
                                case Select(qual, nme.apply):
                                    match qual.tpe.widen:
                                    case defn.PolyFunctionOf(_):
                                        # Given a poly function, like the one in i6682a:
                                        #    val v = [T] => (y:T) => (x:y.type) => 3
                                        # It's possible to apply `v(v)` which extends to:
                                        #    v.apply[?T](v)
                                        # Requiring the circular constraint `v <: ?T`,
                                        # (because type parameter T occurs in v's type).
                                        # So we create a fresh copy of the outer
                                        # poly method type, so we now extend to:
                                        #    v.apply[?T'](v)
                                        # Where `?T'` is a type var for a T' type parameter,
                                        # leading to the non-circular `v <: ?T'` constraint.
                                        #
                                        # This also happens in `assignType(tree: untpd.TypeApply, ..)`
                                        # to avoid any type arguments, containing the type lambda,
                                        # being applied to the very same type lambda.
                                        poly.newLikeThis(poly.paramNames, poly.paramInfos, poly.resType)
                                    case _: poly
                                case _: poly

                            typeArgs := constrained(poly1, tree)._2.map(_.wrapInTypeTree(tree))
                        convertNewGenericArray(readapt(tree.appliedToTypeTrees(typeArgs)))
            case wtp:
                isStructuralCall = wtp.isValueType and isStructuralTermSelectOrApply(tree)
                if (isStructuralCall): readaptSimplified(handleStructural(tree))
                else:
                    match pt:
                    case (pt: FunProto): newExpr(tree).orElse(adaptToArgs(wtp, pt))
                    case (pt: PolyProto) if not wtp.isImplicitMethod: tryInsertApplyOrImplicit(tree, pt, locked)(tree)  # error will be reported in typedTypeApply
                    case _: if (ctx.mode `is` Mode.Type): adaptType(tree.tpe) else: adaptNoArgs(wtp)

    #[protected]# open def healAdapt(tree: Tree, pt: Type)(using Context): Tree = tree
    """ Hook for inheriting Typers to do a last-effort adaptation. If a different
        tree is returned, we will re-adapt that one, otherwise we issue a type error afterwards.
       ``
    """

    open def hasInliningErrors(using Context): Boolean = False
    """ True if this inline typer has already issued errors"""

    #[protected]# open def matchingApply(methType: MethodOrPoly, pt: FunProto)(using Context): Boolean =
        """ Does the "contextuality" of the method type `methType` match the one of the prototype `pt`?
            This is the case if
             - both are contextual, or
             - neither is contextual, or
             - the prototype is contextual and the method type is implicit.
            The last rule is there for a transition period; it allows to mix `with` applications
            with old-style context functions.
            Overridden in `ReTyper`, where all applications are treated the same
        """
        isUsingApply = pt.applyKind == ApplyKind.Using
        methType.isContextualMethod == isUsingApply or methType.isImplicitMethod and isUsingApply  # for a transition allow `using` arguments for regular implicit parameters

    #[protected]# open def checkEqualityEvidence(tree: tpd.Tree, pt: Type)(using Context): Tree =
        """ Check that `tree == x: pt` is typeable. Used when checking a pattern
            against a selector of type `pt`. This implementation accounts for
            user-defined definitions of `==`.

            Overwritten to no-op in ReTyper.
        """
        match tree:
        case (_: RefTree) | (_: Literal) if not isVarPattern(tree) and not (pt <:< tree.tpe):
            withMode(Mode.GadtConstraintInference)(TypeComparer.constrainPatternType(tree.tpe, pt))
            Linter.warnOnImplausiblePattern(tree, pt)

            cmp =
                untpd.Apply(untpd.Select(untpd.TypedSplice(tree), nme.EQ), untpd.TypedSplice(dummyTreeOfType(pt)))

            typedExpr(cmp, defn.BooleanType)
        case _: ()
        tree

    private def checkStatementPurity(tree: tpd.Tree)(original: untpd.Tree, exprOwner: Symbol, isUnitExpr: Boolean)(using Context): Unit =
        if:
            not tree.tpe.isErroneous and not ctx.isAfterTyper and tree.matchWith:
                case Inlined(_, Nil, Literal(k)) if k.tag == UnitTag: False  # e.g., assert(2 + 2 == 4)
                case tree: isPureExpr(tree) and not isSelfOrSuperConstrCall(tree)
        :
            match tree:
            case closureDef(meth) if meth.span == meth.rhs.span.toSynthetic and not untpd.isFunction(original):
                # It's a synthesized lambda, for instance via an eta expansion: report a hard error
                # There are two tests for synthetic lambdas which both have to be true.
                # The first test compares spans of closure definition with the closure's right hand
                # side. This is usually accurate but can fail for compiler-generated test code.
                # See repl.DocTests for two failing tests. The second tests rules out closures
                # if the original tree was a lambda. This does not work always either since
                # sometimes we do not have the original anymore and use the transformed tree instead.
                # But taken together, the two criteria are quite accurate.
                missingArgs(tree, tree.tpe.widen)
            case tree:
                withDiscardWarnable(tree): warnable =>
                    msg =
                        if isUnitExpr: PureUnitExpression(original, warnable.tpe)
                        else: PureExpressionInStatementPosition(original, exprOwner)

                    report.warning(msg, original.srcPos)

    private def checkValueDiscard(tree: tpd.Tree)(using Context): Unit =
        if ctx.settings.Whas.valueDiscard and not ctx.isAfterTyper:
            withDiscardWarnable(tree)(warnable => report.warning(ValueDiscarding(warnable.tpe), tree.srcPos))

    # Check if the tree was ascribed to `Unit` explicitly to silence the warning.
    private def withDiscardWarnable(tree: tpd.Tree)(op: tpd.Tree => Unit)(using Context): Unit =
        def exempt(tree: tpd.Tree): Boolean = isThisTypeResult(tree) or isAscribedToUnit(tree)

        def recur(tree: tpd.Tree): Unit =
            match tree:
            case (tree: Inlined): if not exempt(tree.call): recur(tree.expansion)
            case tree: if not exempt(tree): op(tree)

        recur(tree)

    #[protected]# open def typedScala2MacroBody(call: untpd.Tree)(using Context): Tree =
        """ Types the body Scala 2 macro declaration `def f = macro <body>`"""
        # TODO check that call is to a method with valid signature
        def typedPrefix(tree: untpd.RefTree)(splice: Context ?=> Tree => Tree)(using Context): Tree =
            tryAlternatively(splice(typedExpr(tree, defn.AnyType))):
                # Try to type as a macro bundle
                ref =
                    match tree:
                    case Ident(name): untpd.Ident(name.toTypeName).withSpan(tree.span)
                    case Select(qual, name): untpd.Select(qual, name.toTypeName).withSpan(tree.span)

                bundle =
                    untpd.Apply(untpd.Select(untpd.New(ref), nme.CONSTRUCTOR), untpd.Literal(Constant(None))).withSpan:
                        call.span

                bundle1 = typedExpr(bundle, defn.AnyType)
                bundleVal = SyntheticValDef(NameKinds.UniqueName.fresh(nme.bundle), bundle1).withSpan(call.span)
                tpd.Block(List(bundleVal), splice(tpd.ref(bundleVal.symbol))).withSpan(call.span)

        if ctx.phase.isTyper:
            match call:
            case untpd.Ident(nme.???): ()  # Instinsic macros ignored
            case _:
                if not config.Feature.scala2ExperimentalMacroEnabled:
                    report.error(
                        em"Scala 2 macro definition needs to be enabled\n                  |by making the implicit value scala.language.experimental.macros visible.\n                  |This can be achieved by adding the import clause 'import scala.language.experimental.macros'\n                  |or by setting the compiler option -language:experimental.macros.\n                ",
                        call.srcPos
                    )
            match call:
            case (call: untpd.Ident): typedIdent(call, defn.AnyType)
            case untpd.Select(qual: untpd.RefTree, name):
                typedPrefix(qual): qual =>
                    call2 = untpd.Select(untpd.TypedSplice(qual), name).withSpan(call.span)
                    typedSelect(call2, defn.AnyType)
            case untpd.TypeApply(untpd.Select(qual: untpd.RefTree, name), targs):
                typedPrefix(qual): qual =>
                    call2 = untpd.TypeApply(untpd.Select(untpd.TypedSplice(qual), name), targs).withSpan(call.span)
                    typedTypeApply(call2, defn.AnyType)
            case _:
                report.error(em"Invalid Scala 2 macro {call}", call.srcPos)
                EmptyTree
        else: typedExpr(call, defn.AnyType)

    private def insertGadtCast(tree: Tree, wtp: Type, pt: Type)(using Context): Tree =
        """ Insert GADT cast to target type `pt` on the `tree`
             so that -Ycheck in later phases succeeds.
            The check "safeToInstantiate" in `maximizeType` works to prevent unsound GADT casts.
        """
        target =
            if tree.tpe.isSingleton:
                # In the target type, when the singleton type is intersected, we also intersect
                #   the GADT-approximated type of the singleton to avoid the loss of
                #   information. See #15646.
                gadtApprox = Inferencing.approximateGADT(wtp)
                gadts.println(i"gadt approx {wtp} ~~~ {gadtApprox}")

                conj =
                    match TypeComparer.testSubType(gadtApprox, pt):
                    case CompareResult.OK:
                        # GADT approximation of the tree type is a subtype of expected type under empty GADT
                        #   constraints, so it is enough to only have the GADT approximation.
                        AndType(tree.tpe, gadtApprox)
                    case _:
                        # In other cases, we intersect both the approximated type and the expected type.
                        AndType(AndType(tree.tpe, gadtApprox), pt)

                if tree.tpe.isStable and not conj.isStable:
                    # this is needed for -Ycheck. Without the annotation Ycheck will
                    # skolemize the result type which will lead to different types before
                    # and after checking. See i11955.scala.
                    AnnotatedType(conj, Annotation(defn.UncheckedStableAnnot, tree.symbol.span))
                else: conj
            else: pt

        if target.existsPart(_.isInstanceOf[ProtoType]):
            # we want to avoid embedding a SelectionProto in a Conversion, as the result type
            # as it might end up within a GADT cast type, e.g. tests/pos/i15867.scala
            # so we just bail - in that example, a GADT cast will be insert on application, so it compiles.
            # but tests/pos/i18062.scala is an example with a polymorphic method, which requires type variables to
            # be applied to the tree and then constrained before they match the prototype.
            # so rather than try to handle all that before calling adapt, let's just bail on this side.
            tree
        else:
            gadts.println(i"insert GADT cast from {tree} to {target}")
            tree.cast(target)
    end insertGadtCast
