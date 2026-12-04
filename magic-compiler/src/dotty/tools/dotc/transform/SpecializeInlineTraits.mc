# package dotty.tools.dotc
# package transform
from .core import *
from .Flags import *
from .Contexts import *
from .Symbols import *
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.ast.Trees import *
from .dotty.tools.dotc.quoted import *
from .dotty.tools.dotc.inlines import Inlines
from .dotty.tools.dotc.ast import TreeMapWithImplicits
from .dotty.tools.dotc.core.DenotTransformers import SymTransformer
from .dotty.tools.dotc.staging import StagingLevel
from .dotty.tools.dotc.core.SymDenotations import SymDenotation
from .dotty.tools.dotc.core.StdNames import str, nme
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core.Names import Name, TermName
from scala.collection import mutable
from .dotty.tools.dotc.transform.MegaPhase import MiniPhase
from .dotty.tools.dotc.inlines.Inlines import InlineTraitState
from .dotty.tools.dotc.ast import TreeTypeMap
from scala.util.chaining import *

open class SpecializeInlineTraits extends MiniPhase:
    from .tpd import *
    override open def phaseName: String = SpecializeInlineTraits.name
    override open def description: String = SpecializeInlineTraits.description
    override open def changesMembers: Boolean = True
    override open def changesParents: Boolean = True
    override open def runsAfter: Set[String] = Set("desugarSpecializedTraits")

    private def inlineTraitCtx(using Context): Context =
        ctx.fresh.setInlineTraitState:
            ctx.inlineTraitState.copyInPhase(InlineTraitState.InlineContext.InlineTraits)

    private val seen = mutable.Set.empty[Symbol]  # Ensure we don't inline into the same child class multiple times even though we repeatedly check for nested inlines.

    private def inlineInlineTraitsIfNew(tree: Tree)(using Context) =
        if not seen.contains(tree.symbol):
            seen.add(tree.symbol)
            Inlines.inlineParentInlineTraits(tree)(using inlineTraitCtx)
        else: tree

    private def shouldInline(tree: Tree)(using Context) =
        Inlines.needsInlining(tree)(using inlineTraitCtx)

    override open def transformTypeDef(tree: TypeDef)(using Context): Tree =
        # We need to inline recursively because inlining may create further opportunities for inlining.
        # Notably this does limit the composition potential of this miniphase.
        if not ctx.compilationUnit.hasSpecializations: tree
        else:
            new TreeMapWithPreciseStatContexts:
                override def transform(tree: Tree)(using Context): Tree =
                    match tree:
                    # We may need to inline inline traits into the bodies of methods defined inside inline traits.
                    case (tree: TypeDef) if tree.symbol.isInlineTrait:
                        Inlines.checkAndTransformInlineTrait(tree).pipe(tree => if shouldInline(tree): inlineInlineTraitsIfNew(tree) else: tree).pipe:
                            super.transform
                    case (tree: TypeDef) if shouldInline(tree):
                        if tree.symbol.isAllOf(Trait, butNot = Inline):
                            def constructorHasTermParam(sym: ClassSymbol): Boolean =
                                sym.primaryConstructor.paramSymss.exists(paramList => paramList.nonEmpty and paramList.head.isTerm)

                            problemParents =
                                tree.symbol.info.parents.filter: parent =>
                                    match parent.classSymbol:
                                    case NoSymbol: False
                                    case (classSymbol: ClassSymbol): classSymbol.isInlineTrait and constructorHasTermParam(classSymbol)

                            problemParents.foreach: parent =>
                                message =
                                    s"\n                Only parameterless inline traits may be extended by ordinary traits. \n                Make {tree.symbol} inline or remove inline {parent.typeSymbol}'s parameter list.\n              "

                                report.error(message, tree.srcPos)
                        inlineInlineTraitsIfNew(tree).pipe(super.transform)
                    case t: super.transform(t)
            .transform(tree)

    # TODO: check that things are inlined properly
    #override def checkPostCondition(tree: Tree)(using Context): Unit = ???

    private object ConcreteParentStripper extends TreeAccumulator[Tree]:
        def apply(tree: Tree)(using Context): Tree = apply(tree, tree)

        override def apply(x: Tree, tree: Tree)(using Context): Tree =
            match tree:
            case (ident: Ident): ident
            case (tpt: TypeTree): tpt
            case _: foldOver(x, tree)

object SpecializeInlineTraits:
    val name: String = "specializeInlineTraits"
    val description: String = "inline the code of inline traits"
