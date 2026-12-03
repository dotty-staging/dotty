# package dotty.tools.dotc.transform
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from .dotty.tools.dotc import report
from .dotty.tools.dotc.reporting import Message
from .dotty.tools.dotc.reporting.messages import TypeParameterShadowsType, PrivateShadowsType
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.util import Property, SrcPos
from .dotty.tools.dotc.core.Names import Name
from .dotty.tools.dotc.core.Symbols import Symbol
from .dotty.tools.dotc.ast.tpd import TreeTraverser
from .dotty.tools.dotc.core import Symbols
from .dotty.tools.dotc.core.Denotations import SingleDenotation
from .dotty.tools.dotc.ast.Trees import Ident
from .dotty.tools.dotc.core.Names import SimpleName

open class CheckShadowing extends MiniPhase:
    from .CheckShadowing import *
    private val _key = Property.Key[ShadowingData]

    private def shadowingDataApply[U](f: ShadowingData => U)(using Context): Context =
        ctx.property(_key).foreach(f)
        ctx

    override open def phaseName: String = CheckShadowing.name
    override open def description: String = CheckShadowing.description
    override open def isEnabled(using Context): Boolean = ctx.settings.WshadowHas.any

    override open def isRunnable(using Context): Boolean =
        super.isRunnable and ctx.settings.WshadowHas.any and not ctx.isJava

    override open def prepareForUnit(tree: tpd.Tree)(using Context): Context =
        data = ShadowingData()
        fresh = ctx.fresh.setProperty(_key, data)
        shadowingDataApply(sd => sd.registerRootImports())(using fresh)

    override open def transformUnit(tree: tpd.Tree)(using Context): tpd.Tree =
        shadowingDataApply(sd => reportShadowing(sd.getShadowingResult))
        tree

    override open def prepareForPackageDef(tree: tpd.PackageDef)(using Context): Context =
        shadowingDataApply(sd => sd.inNewScope())
        ctx

    override open def prepareForTemplate(tree: tpd.Template)(using Context): Context =
        shadowingDataApply(sd => sd.inNewScope())
        ctx

    override open def prepareForBlock(tree: tpd.Block)(using Context): Context =
        shadowingDataApply(sd => sd.inNewScope())
        ctx

    override open def prepareForOther(tree: tpd.Tree)(using Context): Context =
        importTraverser.traverse(tree)
        ctx

    override open def prepareForValDef(tree: tpd.ValDef)(using Context): Context =
        shadowingDataApply(sd => sd.registerPrivateShadows(tree))

    override open def prepareForTypeDef(tree: tpd.TypeDef)(using Context): Context =
        sym = tree.symbol
        if sym.isAliasType: #[ if alias, the parent is the current symbol ]# nestedTypeTraverser(sym).traverse(tree.rhs)
        if sym.`is`(Param):  # if param, the parent is up
            owner = sym.owner
            parent = if (owner.isConstructor): owner.owner else: owner
            nestedTypeTraverser(parent).traverse(tree.rhs)(using ctx.outer)
            if isValidTypeParamOwner(sym.owner): shadowingDataApply(sd => sd.registerCandidate(parent, tree))
        ctx

    override open def transformPackageDef(tree: tpd.PackageDef)(using Context): tpd.Tree =
        shadowingDataApply(sd => sd.outOfScope())
        tree

    override open def transformBlock(tree: tpd.Block)(using Context): tpd.Tree =
        shadowingDataApply(sd => sd.outOfScope())
        tree

    override open def transformTemplate(tree: tpd.Template)(using Context): tpd.Tree =
        shadowingDataApply(sd => sd.outOfScope())
        tree

    override open def transformTypeDef(tree: tpd.TypeDef)(using Context): tpd.Tree =
        # Do not register for constructors the work is done for the Class owned equivalent TypeDef
        if tree.symbol.`is`(Param) and isValidTypeParamOwner(tree.symbol.owner):
            shadowingDataApply(sd => sd.computeTypeParamShadowsFor(tree.symbol.owner)(using ctx.outer))
        # No need to start outer here, because the TypeDef reached here it's already the parent
        if tree.symbol.isAliasType:
            shadowingDataApply(sd => sd.computeTypeParamShadowsFor(tree.symbol)(using ctx))
        tree

    private def isValidTypeParamOwner(owner: Symbol)(using Context): Boolean =
        not owner.isConstructor and not owner.`is`(Synthetic) and not owner.`is`(Exported)

    private def reportShadowing(warnings: List[ShadowWarning])(using Context): Unit =
        warnings.sortBy(w => (w.pos.line, w.pos.startPos.column)).foreach(w => report.warning(w.msg, w.pos))

    private def nestedTypeTraverser(parent: Symbol) =
        new TreeTraverser:
            from .tpd import *

            override def traverse(tree: tpd.Tree)(using Context): Unit =
                match tree:
                case (t: tpd.TypeDef):
                    newCtx = shadowingDataApply(sd => sd.registerCandidate(parent, t))
                    traverseChildren(tree)(using newCtx)
                case _: traverseChildren(tree)
            end traverse
    end nestedTypeTraverser

    # To reach the imports during a miniphase traversal
    private def importTraverser =
        new TreeTraverser:
            from .tpd import *

            override def traverse(tree: tpd.Tree)(using Context): Unit =
                match tree:
                case (t: tpd.Import):
                    newCtx = shadowingDataApply(sd => sd.registerImport(t))
                    traverseChildren(tree)(using newCtx)
                case _: traverseChildren(tree)
end CheckShadowing

object CheckShadowing:
    val name = "checkShadowing"
    val description = "check for elements shadowing other elements in scope"

    private case class ShadowWarning(pos: SrcPos, msg: Message)
    """ A shadow warning containing a message and its position"""

    private class ShadowingData:
        from .collection.mutable import Set as MutSet, Map as MutMap, Stack as MutStack
        private val rootImports = MutSet[SingleDenotation]()
        private val explicitsImports = MutStack[MutSet[tpd.Import]]()
        private val renamedImports = MutStack[MutMap[SimpleName, Name]]()  # original name -> renamed name
        private val typeParamCandidates = MutMap[Symbol, Seq[tpd.TypeDef]]().withDefaultValue(Seq())
        private val typeParamShadowWarnings = MutSet[ShadowWarning]()
        private val privateShadowWarnings = MutSet[ShadowWarning]()

        def inNewScope()(using Context) =
            explicitsImports.push(MutSet())
            renamedImports.push(MutMap())

        def outOfScope()(using Context) =
            explicitsImports.pop()
            renamedImports.pop()

        def registerRootImports()(using Context) =
            """ Register the Root imports (at once per compilation unit)"""
            langPackageName = ctx.definitions.JavaLangPackageVal.name.toSimpleName  # excludes lang package
            rootImports.addAll:
                ctx.definitions.rootImportTypes.withFilter(_.name.toSimpleName != langPackageName).flatMap:
                    _.typeMembers

        #[ Register an import encountered in the current scope *]#
        def registerImport(imp: tpd.Import)(using Context) =
            renamedImps =
                imp.selectors.collect: sel =>
                    match sel.renamed:
                    case Ident(rename): (sel.name.toSimpleName, rename)
                .toMap

            explicitsImports.top += imp
            renamedImports.top.addAll(renamedImps)

        def registerCandidate(parent: Symbol, typeDef: tpd.TypeDef) =
            """ Register a potential type definition which could shadows a Type already defined"""
            actual = typeParamCandidates.getOrElseUpdate(parent, Seq())
            typeParamCandidates.update(parent, actual.+:(typeDef))

        def computeTypeParamShadowsFor(parent: Symbol)(using Context): Unit =
            """ Compute if there is some TypeParam shadowing and register if it is the case"""
            typeParamCandidates(parent).foreach: typeDef =>
                sym = typeDef.symbol

                shadowedType =
                    lookForRootShadowedType(sym).orElse(lookForImportedShadowedType(sym)).orElse:
                        lookForUnitShadowedType(sym)

                shadowedType.foreach: shadowed =>
                    if not renamedImports.exists(_.contains(shadowed.name.toSimpleName)):
                        typeParamShadowWarnings += ShadowWarning(typeDef.srcPos, TypeParameterShadowsType(typeDef.symbol, parent, shadowed))

        private def lookForRootShadowedType(symbol: Symbol)(using Context): Option[Symbol] =
            rootImports.find(p => p.name.toSimpleName == symbol.name.toSimpleName).map(_.symbol)

        private def lookForImportedShadowedType(symbol: Symbol)(using Context): Option[Symbol] =
            explicitsImports.flatMap(_.flatMap(imp => symbol.isAnImportedType(imp))).headOption

        private def lookForUnitShadowedType(symbol: Symbol)(using Context): Option[Symbol] =
            if not ctx.owner.exists: `None`
            else:
                declarationScope = ctx.effectiveScope
                res = declarationScope.lookup(symbol.name)
                match res:
                case (s: Symbol) if s.isType and s != symbol: Some(s)
                case _: lookForUnitShadowedType(symbol)(using ctx.outer)

        def registerPrivateShadows(valDef: tpd.ValDef)(using Context): Unit =
            """ Register if the valDef is a private declaration that shadows an inherited field"""
            lookForShadowedField(valDef.symbol).foreach: shadowedField =>
                privateShadowWarnings += ShadowWarning(valDef.startPos, PrivateShadowsType(valDef.symbol, shadowedField))

        private def lookForShadowedField(symDecl: Symbol)(using Context): Option[Symbol] =
            if symDecl.`is`(Private):
                symDeclType = symDecl.info
                bClasses = symDecl.owner.info.baseClasses
                match bClasses:
                case _ :: inherited:
                    inherited.map(classSymbol => symDecl.denot.matchingDecl(classSymbol, symDeclType)).find: sym =>
                        sym.name == symDecl.name
                case Nil: `None`
            else: `None`

        def getShadowingResult(using Context): List[ShadowWarning] =
            """ Get the shadowing analysis's result"""
            val privateWarnings: List[ShadowWarning] =
                if ctx.settings.WshadowHas.privateShadow: privateShadowWarnings.toList else: Nil

            val typeParamWarnings: List[ShadowWarning] =
                if ctx.settings.WshadowHas.typeParameterShadow: typeParamShadowWarnings.toList else: Nil

            privateWarnings ++ typeParamWarnings

        extension (sym: Symbol):
            private def isAnImportedType(imp: tpd.Import)(using Context): Option[Symbol] =
                """ Looks after any type import symbol in the given import that matches this symbol"""
                val tpd.Import(qual, sels) = imp
                hasWildcard = sels.exists(sel => sel.isWildcard and not sel.isGiven)
                simpleSelections = if hasWildcard: qual.tpe.member(sym.name).alternatives else: Nil
                typeSelections = sels.flatMap(n => qual.tpe.member(n.name.toTypeName).alternatives)
                sels.find(`is` => `is`.rename.toSimpleName == sym.name.toSimpleName).map(_.symbol).orElse(typeSelections.map(_.symbol).find(sd => sd.name == sym.name)).orElse:
                    simpleSelections.map(_.symbol).find(sd => sd.name == sym.name)
    end ShadowingData
end CheckShadowing
