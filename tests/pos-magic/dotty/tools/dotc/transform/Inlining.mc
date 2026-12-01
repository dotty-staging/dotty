# package dotty.tools.dotc
# package transform
from .dotty.tools import printOnAssertionError
from .ast import tpd
from .ast.Trees import *
from .ast import TreeMapWithTrackedStats
from .core import *
from .Flags import *
from .Decorators import *
from .Contexts import *
from .Symbols import *
from .Decorators import *
from .config.Printers import inlining
from .DenotTransformers import IdentityDenotTransformer
from .MacroAnnotations import hasMacroAnnotation
from .inlines import Inlines
from .quoted import *
from .sbt import AbstractExtractDependenciesCollector, DependencyRecorder
from .staging import StagingLevel
from .util import Property
from scala.collection import mutable

open class Inlining extends MacroTransform, IdentityDenotTransformer:
    """Inlines all calls to inline methods that are not in an inline method or a quote.

       The following flags affect this phase:
         -Ydump-sbt-inc
    """
    private val _self_ : {self} = self
    from .tpd import *
    override open def phaseName: String = Inlining.name
    override open def description: String = Inlining.description
    override open def allowsImplicitSearch: Boolean = True
    override open def changesMembers: Boolean = True

    override open def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        units1 = super.runOn(units)
        if ctx.runZincPhases: ctx.run.nn.asyncTasty.foreach(_.signalDependenciesSent())
        units1

    override #[protected]# open def run(using Context): Unit =
        unit = ctx.compilationUnit
        if unit.needsInlining or unit.hasMacroAnnotations: super.run
        if ctx.runZincPhases: unit.depRecorder.sendToZinc()

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case PackageDef(pid, _) if tree.symbol.owner == defn.RootClass:
            new TreeTraverser:
                def traverse(tree: Tree)(using Context): Unit =
                    match tree:
                    case (tree: RefTree) if not Inlines.inInlineContext and StagingLevel.level == 0:
                        assert(not tree.symbol.isInlineMethod, tree.show)
                    case _: traverseChildren(tree)
            .traverse(tree)
        case _: ()

    open def newTransformer(using Context): Transformer =
        new Transformer:
            override def transform(tree: tpd.Tree)(using Context): tpd.Tree =
                collector =
                    if ctx.runZincPhases: Some(ExtractInlineDependenciesCollector(ctx.compilationUnit.depRecorder))
                    else: `None`

                InliningTreeMap(collector).transform(tree)

    private class ExtractInlineDependenciesCollector(rec: DependencyRecorder) extends AbstractExtractDependenciesCollector(rec):
        override def traverse(tree: Tree)(using Context): Unit =
            """ Traverse the tree of a source file and record the dependencies and used names which
                can be retrieved using `rec`.
            """
            recordTree(tree)
            traverseChildren(tree)
    end ExtractInlineDependenciesCollector

    private class InliningTreeMap(collector: Option[ExtractInlineDependenciesCollector]) extends TreeMapWithTrackedStats:
        private val newTopClasses = MutableSymbolMap[mutable.ListBuffer[Tree]]()
        """ List of top level classes added by macro annotation in a package object.
            These are added to the PackageDef that owns this particular package object.
        """

        private var transformDepth: Int := 0
        """ Depth of the recursive `transform` invocation. The post-walk that records
            inline dependencies only needs to run on the outermost call: inner calls
            produce subtrees that are already contained in the outer result, and
            walking them per-level makes the traversal O(n*d) instead of O(n).
        """

        private val inlineFinder =
            new tpd.TreeTraverser:
                override def traverse(tree: Tree)(using Context): Unit =
                    printOnAssertionError(i"assertion failed while traversing {tree}"):
                        match tree:
                        case (tree: Inlined): collector.foreach(_.traverse(tree))
                        case (vd: ValDef) if vd.symbol.`is`(ModuleVal): ()
                        # Don't visit module val
                        case (t: Template) if t.symbol.owner.`is`(ModuleClass):
                            # Don't visit self type of module class
                            traverse(t.constr)
                            t.parents.foreach(traverse)
                            t.body.foreach(traverse)
                        case _: traverseChildren(tree)

        override def transform(tree: Tree)(using Context): Tree =
            transformDepth += 1

            result =
                try:
                    match tree:
                    case (tree: MemberDef):
                        # Fetch the latest tracked tree (It might have already been transformed by its companion)
                        transformMemberDef(getTracked(tree.symbol).getOrElse(tree))
                    case (_: Typed) | (_: Block): super.transform(tree)
                    case (_: PackageDef):
                        match super.transform(tree):
                        case (tree1: PackageDef):
                            match newTopClasses.get(tree.symbol.moduleClass):
                            case Some(topClasses):
                                newTopClasses.remove(tree.symbol.moduleClass)
                                newStats = tree1.stats ::: topClasses.result()
                                cpy.PackageDef(tree1)(tree1.pid, newStats)
                            case _: tree1
                        case tree1: tree1
                    case _:
                        if tree.isType: tree
                        else if Inlines.needsInlining(tree):
                            match tree:
                            case (tree: UnApply):
                                fun1 = Inlines.inlinedUnapplyFun(tree.fun)
                                super.transform(cpy.UnApply(tree)(fun = fun1))
                            case _:
                                tree1 = super.transform(tree)
                                if tree1.tpe.isError: tree1 else: Inlines.inlineCall(tree1)
                        else: super.transform(tree)
                finally: transformDepth -= 1

            if transformDepth == 0: inlineFinder.traverse(result)
            result

        private def transformMemberDef(tree: MemberDef)(using Context): Tree =
            if tree.symbol.`is`(Inline): tree
            else if tree.symbol.`is`(Param): super.transform(tree)
            else if not tree.symbol.isPrimaryConstructor and StagingLevel.level == 0 and tree.symbol.hasMacroAnnotation:
                # Fetch the companion's tree
                companionSym =
                    if tree.symbol.`is`(ModuleClass): tree.symbol.companionClass
                    else if tree.symbol.`is`(ModuleVal): NoSymbol
                    else: tree.symbol.companionModule.moduleClass

                # Expand and process MacroAnnotations
                companion = getTracked(companionSym)
                val (trees, newCompanion) = MacroAnnotations.expandAnnotations(tree, companion)
                # Enter the new symbols & Update the tracked trees
                (newCompanion.toList ::: trees).foreach(tree => MacroAnnotations.enterMissingSymbols(tree, _self_))
                # Perform inlining on the expansion of the annotations
                trees1 = trees.map(super.transform)
                trees1.foreach(updateTracked)
                if newCompanion `ne` companion: newCompanion.map(super.transform).foreach(updateTracked)
                # Find classes added to the top level from a package object
                val (topClasses, trees2) =
                    if ctx.owner.isPackageObject: trees1.partition(_.symbol.owner == ctx.owner.owner)
                    else: (Nil, trees1)
                if topClasses.nonEmpty:
                    newTopClasses.getOrElseUpdate(ctx.owner.owner, new mutable.ListBuffer) ++= topClasses
                flatTree(trees2)
            else: updateTracked(super.transform(tree))
        end transformMemberDef

object Inlining:
    val name: String = "inlining"
    val description: String = "inline and execute macros"
