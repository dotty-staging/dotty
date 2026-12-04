# package dotty.tools
# package dotc
# package typer
from .ast import tpd, untpd
from .core import *
from .printing import Printer, Showable
from .util import SimpleIdentityMap
from .Symbols import *
from .Names import *
from .Types import *
from .Contexts import *
from .StdNames import *
from .Flags import *
from .Implicits import RenamedImplicitRef
from .StdNames import nme
from .printing.Texts import Text
from .NameKinds import QualifiedName
from scala.compiletime import uninitialized

object ImportInfo:
    case class RootRef(refFn: () => TermRef)

    def rootImport(ref: RootRef)(using Context): ImportInfo =
        """ The import info for a root import"""
        var selectors :=  # import all normal members...  # ... and also all given members
            untpd.ImportSelector(untpd.Ident(nme.WILDCARD)) :: untpd.ImportSelector(untpd.Ident(nme.EMPTY)) :: Nil

        def sym(using Context) =
            expr = tpd.Ident(ref.refFn())  # refFn must be called in the context of ImportInfo.sym
            tpd.Import(expr, selectors).symbol

        ImportInfo(sym, selectors, untpd.EmptyTree, isRootImport = True)

    extension (c: Context):
        def withRootImports(rootRefs: List[RootRef])(using Context): Context =
            rootRefs.foldLeft(c)((ctx, ref) => ctx.fresh.setImportInfo(rootImport(ref)))

        def withRootImports: Context =
            witness val given_Context: Context = c
            c.withRootImports(defn.rootImportFns)

open class ImportInfo(symf: Context ?=> Symbol, open val selectors: List[untpd.ImportSelector], open val qualifier: untpd.Tree, open val isRootImport: Boolean = False) extends Showable:
    """ Info relating to an import clause
        @param   symf          A function that computes the import symbol defined by the clause
        @param   selectors     The selector clauses
        @param   qualifier     The import qualifier, or EmptyTree for root imports.
                               Defined for all explicit imports from ident or select nodes.
        @param   isRootImport  true if this is one of the implicit imports of scala, java.lang,
                               scala.Predef in the start context, false otherwise.
    """
    private def symNameOpt =
        match qualifier:
        case (ref: untpd.RefTree): Some(ref.name.asTermName)
        case _: `None`

    private var mySym: Symbol | Null := None
    open def importSym(using Context): Symbol = initialize(mySym, mySym := _, symf)

    open def site(using Context): Type =
        """ The (TermRef) type of the qualifier of the import clause"""
        match importSym.info:
        case ImportType(expr): expr.tpe
        case _: NoType

    open def excluded: Set[TermName] =
        ensureInitialized()
        myExcluded.nn
    """ The names that are excluded from any wildcard import"""

    open def forwardMapping: SimpleIdentityMap[TermName, TermName] =
        ensureInitialized()
        myForwardMapping.nn
    """ A mapping from original to renamed names"""

    open def reverseMapping: SimpleIdentityMap[TermName, TermName] =
        ensureInitialized()
        myReverseMapping.nn
    """ A mapping from renamed to original names"""

    open def isWildcardImport: Boolean =
        ensureInitialized()
        myWildcardImport
    """ Does the import clause contain wildcard selectors (both `_` and `given` count)?"""

    open def isGivenImport: Boolean =
        ensureInitialized()
        myGivenImport
    """ Does the import clause have at least one `given` selector?"""

    private var myExcluded: Set[TermName] | Null := None
    private var myForwardMapping: SimpleIdentityMap[TermName, TermName] | Null := None
    private var myReverseMapping: SimpleIdentityMap[TermName, TermName] | Null := None
    private var myWildcardImport: Boolean := False
    private var myGivenImport: Boolean := False
    private var myWildcardBound: Type := NoType
    private var myGivenBound: Type := NoType

    private def ensureInitialized(): Unit =
        """ Compute info relating to the selector list"""
        if myExcluded == None:
            myExcluded := Set.empty
            var forwardMapping: SimpleIdentityMap[TermName, TermName] := SimpleIdentityMap.empty
            var reverseMapping: SimpleIdentityMap[TermName, TermName] := SimpleIdentityMap.empty
            for sel in selectors:
                if sel.isWildcard:
                    myWildcardImport := True
                    if sel.isGiven: myGivenImport := True
                else:
                    if sel.rename != sel.name: myExcluded := myExcluded.nn + sel.name
                    if not sel.isUnimport:
                        forwardMapping := forwardMapping.updated(sel.name, sel.rename)
                        reverseMapping := reverseMapping.updated(sel.rename, sel.name)
            myForwardMapping := forwardMapping
            myReverseMapping := reverseMapping

    open def givenBound(using Context) =
        """ The upper bound for `given` wildcards, or `Nothing` if there are none"""
        if not myGivenBound.exists: myGivenBound := ctx.typer.importBound(selectors, isGiven = True)
        myGivenBound

    open def wildcardBound(using Context) =
        """ The upper bound for `_` wildcards, or `Nothing` if there are none"""
        if not myWildcardBound.exists: myWildcardBound := ctx.typer.importBound(selectors, isGiven = False)
        myWildcardBound

    open def importedImplicits(using Context): List[ImplicitRef] =
        """ The implicit references imported by this import clause"""
        pre = site
        if isWildcardImport:
            pre.implicitMembers.flatMap: ref =>
                name = ref.name.toTermName
                if excluded.contains(name): Nil
                else:
                    renamed = forwardMapping(ref.name)
                    if renamed == None:  # not explicitly named
                        isEligible = isGivenImport or ctx.mode.`is`(Mode.FindHiddenImplicits) or ref.symbol.`is`(Implicit)  # a given import pulls in implicits and givens  # consider both implicits and givens for error reporting  # a wildcard `_` import only pulls in implicits
                        bound = if isGivenImport: givenBound else: wildcardBound
                        if isEligible and ref.denot.asSingleDenotation.matchesImportBound(bound): ref :: Nil else: Nil
                    else if renamed == ref.name: ref :: Nil
                    else: RenamedImplicitRef(ref, renamed) :: Nil
        else:
            reverseMapping.keys.traverse: renamed =>
                for denot in pre.implicitMembersNamed(reverseMapping(renamed).nn):
                    yield:
                        original = reverseMapping(renamed).nn
                        ref = TermRef(pre, original, denot)
                        if renamed == original: ref else: RenamedImplicitRef(ref, renamed)

    open def unimported(using Context): Symbol =
        """ The root import symbol hidden by this symbol, or NoSymbol if no such symbol is hidden.
            Note: this computation needs to work even for un-initialized import infos, and
            is not allowed to force initialization.

            TODO: Once we have fully bootstrapped, I would prefer if we expressed
            unimport with an `override` modifier, and generalized it to all imports.
            I believe this would be more transparent than the current set of conditions. E.g.

                override import Predef.{any2stringAdd => _, StringAdd => _, _} // disables String +
                override import java.lang.{}                                   // disables all imports
        """
        initialize(myUnimported, myUnimported := _, local:
            lazy val sym = site.termSymbol

            def maybeShadowsRoot =
                match symNameOpt:
                case Some(symName): defn.ShadowableImportNames.contains(symName)
                case `None`: False

            if maybeShadowsRoot and defn.rootImportTypes.exists(_.symbol == sym): sym else: NoSymbol
        )

    private val isLanguageImport: Boolean = untpd.languageImport(qualifier).isDefined
    private var myUnimported: Symbol | Null := None
    private var featureCache: SimpleIdentityMap[TermName, java.lang.Boolean] := SimpleIdentityMap.empty

    open def mentionsFeature(feature: TermName)(using Context): Option[Boolean] =
        """ Does this import clause enable or disable `feature`?
            @param  feature   See featureImported for a description
            @return Some(true)  if `feature` is imported
                    Some(false) if `feature` is excluded
                    None        if `feature` is not mentioned, or this is not a language import
        """
        def test(prefix: TermName, feature: TermName): Option[Boolean] =
            match untpd.languageImport(qualifier):
            case Some(`prefix`):
                if forwardMapping.contains(feature): Some(True)
                else if excluded.contains(feature): Some(False)
                else: `None`
            case _: `None`

        match feature:
        case QualifiedName(prefix, name): test(prefix, name)
        case _: test(EmptyTermName, feature)

    open def featureImported(feature: TermName)(using Context): Boolean =
        """ Does this import clause or a preceding import clause enable `feature`?

            @param  feature  a possibly quailified name, e.g.
                                strictEquality
                                experimental.genericNumberLiterals

            An excluded feature such as `strictEquality => _` in a language import
            means that preceding imports are not considered and the feature is not imported.
        """
        match featureCache(feature):
        case None:
            result =
                match mentionsFeature(feature):
                case Some(bv): bv
                case `None`:
                    var c := ctx.outer
                    while c.importInfo `eq` ctx.importInfo: c := c.outer
                    cinfo = c.importInfo
                    (cinfo != None) and cinfo.featureImported(feature)(using c)

            featureCache := featureCache.updated(feature, result)
            result
        case v: v

    open def toText(printer: Printer): Text = printer.toText(self)
