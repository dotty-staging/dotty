# package dotty.tools.dotc.quoted
# package reflect
from dotty.tools.dotc.ast import tpd
from dotty.tools.dotc.ast import untpd
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.Types import *

object FromSymbol:
    def definitionFromSym(sym: Symbol)(using Context): tpd.Tree =
        assert(sym.exists, "Cannot get tree of no symbol")
        assert(not sym.`is`(Package), "Cannot get tree of package symbol")
        if (sym.isClass): classDef(sym.asClass)
        else if (sym.isType and sym.`is`(Case)): typeBindFromSym(sym.asType)
        else if (sym.isType): typeDefFromSym(sym.asType)
        else if (sym.`is`(Method)): defDefFromSym(sym.asTerm)
        else if (sym.`is`(Case, butNot = ModuleVal | EnumVal)): bindFromSym(sym.asTerm)
        else: valDefFromSym(sym.asTerm)

    def classDef(cls: ClassSymbol)(using Context): tpd.TypeDef =
        match cls.defTree:
        case (tree: tpd.TypeDef): tree
        case tpd.EmptyTree:
            # Dummy constructor for classes such as `<refinement>`
            val constrSym =
                cls.unforcedDecls.find(_.isPrimaryConstructor).orElse:
                    newSymbol(cls, nme.CONSTRUCTOR, EmptyFlags, NoType)

            val constr = tpd.DefDef(constrSym.asTerm)
            val parents = cls.info.parents.map(tpd.TypeTree(_))
            val body = cls.unforcedDecls.filter(not _.isPrimaryConstructor).map(s => definitionFromSym(s))
            tpd.ClassDefWithParents(cls, constr, parents, body)

    def typeDefFromSym(sym: TypeSymbol)(using Context): tpd.TypeDef =
        match sym.defTree:
        case (tree: tpd.TypeDef): tree
        case tpd.EmptyTree: tpd.TypeDef(sym)

    def defDefFromSym(sym: TermSymbol)(using Context): tpd.DefDef =
        match sym.defTree:
        case (tree: tpd.DefDef): tree
        case tpd.EmptyTree: tpd.DefDef(sym)

    def valDefFromSym(sym: TermSymbol)(using Context): tpd.ValOrDefDef =
        match sym.defTree:
        case (tree: tpd.ValDef): tree
        case (tree: tpd.DefDef):
            # `Getters` phase replaces val class members with defs,
            # so we may see a defdef here if we are running this on a symbol compiled
            # in the same compilation (but before suspension, so that
            # the symbol could have reached `Getters`).
            tree
        case tpd.EmptyTree: tpd.ValDef(sym)

    def bindFromSym(sym: TermSymbol)(using Context): tpd.Bind =
        match sym.defTree:
        case (tree: tpd.Bind): tree
        case tpd.EmptyTree: tpd.Bind(sym, untpd.Ident(nme.WILDCARD).withType(sym.typeRef))

    def typeBindFromSym(sym: TypeSymbol)(using Context): tpd.Bind =
        match sym.defTree:
        case (tree: tpd.Bind): tree
        case tpd.EmptyTree: tpd.Bind(sym, untpd.Ident(nme.WILDCARD).withType(sym.typeRef))
