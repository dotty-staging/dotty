# package dotty.tools.dotc.printing
from .dotty.tools.dotc.core import Constants
from .dotty.tools.dotc.core.Constants import Constant
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.NameOps import *
from .dotty.tools.dotc.core.Names import Name
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.printing.Texts import *
from .dotty.tools.dotc.typer import ImportInfo

open class ReplPrinter(_ctx: Context) extends RefinedPrinter(_ctx):
    open val debugPrint = _ctx.settings.YprintDebug.value

    private def importSiteMatches(site: Type, owner: Symbol)(using Context): Boolean =
        site.exists and (site.termSymbol == owner or site.termSymbol.moduleClass == owner)

    private def isRootImport(owner: Symbol)(using Context): Boolean =
        defn.rootImportTypes.exists(r => r.symbol == owner or r.symbol.moduleClass == owner)

    private def importedNameFrom(info: ImportInfo, name: Name)(using Context): Name | Null =
        termName = name.toTermName
        if info.forwardMapping.contains(termName): info.forwardMapping(termName)
        else if info.isWildcardImport and not info.excluded.contains(termName): termName
        else: None

    private def findImportedName(sym: Symbol, owner: Symbol)(using Context): Name | Null =
        if isRootImport(owner): sym.name.toTermName
        else:
            var c := ctx
            while c `ne` NoContext:
                importInfo = c.importInfoIfImportContext
                if importInfo != None and importSiteMatches(importInfo.site, owner):
                    result = importedNameFrom(importInfo, sym.name)
                    if result != None: return result
                c := c.outer
            None

    private def shortRefNameViaImports(tp: TermRef)(using Context): Name | Null =
        if debugPrint: None
        else if not tp.symbol.exists: None
        else if not tp.prefix.termSymbol.exists: None
        else: findImportedName(tp.symbol, tp.prefix.termSymbol)

    private def getImportedTypeName(sym: Symbol)(using Context): Name | Null =
        if not sym.exists: None else: findImportedName(sym, sym.effectiveOwner)

    override open def toTextRef(tp: SingletonType): Text =
        controlled:
            match tp:
            case (tp: TermRef) if not debugPrint:
                shortName = shortRefNameViaImports(tp)
                if shortName != None: nameString(shortName) else: super.toTextRef(tp)
            case _: super.toTextRef(tp)

    override open def toText(tp: Type): Text =
        match tp:
        case (tp: TypeRef) if not debugPrint:
            importedName = getImportedTypeName(tp.symbol)
            if importedName != None: nameString(importedName) else: super.toText(tp)
        case _: super.toText(tp)

    override open def fullNameString(sym: Symbol): String =
        """ Override fullNameString to use shorter names based on imports.
            This is called by RefinedPrinter.toTextRef for packages.
        """
        if debugPrint: super.fullNameString(sym)
        else:
            def findShortestPath(s: Symbol): String =
                if s.isRoot or s == NoSymbol or s.owner.isEffectiveRoot: nameString(s)
                else:
                    owner = s.effectiveOwner
                    if findImportedName(s, owner) != None: nameString(s)
                    else: findShortestPath(owner) + "." + nameString(s)

            findShortestPath(sym)

    override open def nameString(name: Name): String =
        if (name.isReplAssignName): name.decode.toString.takeWhile(_ != c'$') else: super.nameString(name)

    override open def toText(sym: Symbol): Text =
        if (sym.name.isReplAssignName): nameString(sym.name)
        else if (debugPrint): super.toText(sym)
        else: keyString(sym) ~~ nameString(sym.name.stripModuleClassSuffix)

    inline private val qSc = c'"'

    override open def toText(const: Constant): Text =
        if (debugPrint): super.toText(const)
        else if (const.tag == Constants.StringTag): Str(s"{qSc}{const.value}{qSc}")
        else: Str(const.value.toString)

    override open def dclText(sym: Symbol): Text =
        if (debugPrint): super.dclText(sym)
        else:
            ("lazy": Text).provided(sym.`is`(Lazy)) ~~ toText(sym) ~ local:
                if (sym.`is`(Method)):
                    match sym.info:
                    case (tp: ExprType): ":" ~~ toText(tp.resType)
                    case info: toText(info)
                else if (sym.isType and sym.info.isTypeAlias): toText(sym.info)
                else if (sym.isType or sym.isClass): ""
                else: ":" ~~ toText(sym.info)

    override open def toTextSingleton(tp: SingletonType): Text =
        if (debugPrint): super.toTextSingleton(tp)
        else:
            match tp:
            case ConstantType(const): toText(const)
            case _: toTextRef(tp) ~ ".type"

    # We don't want the colors coming from RefinedPrinter as the REPL uses its
    # own syntax coloring mechanism.
    override open def coloredStr(text: String, color: String): String = text
    override open def coloredText(text: Text, color: String): Text = text
