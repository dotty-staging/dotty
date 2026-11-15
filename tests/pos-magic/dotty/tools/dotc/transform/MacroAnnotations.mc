# package dotty.tools.dotc
# package transform
from ast import tpd
from ast.Trees import *
import config.Printers.macroAnnot as debug
from core.Annotations import *
from core.Contexts import *
from core.Decorators import *
from core.DenotTransformers import DenotTransformer
from core.Flags import *
from core import MacroClassLoader
from core.Symbols import *
from core.Types import *
from quoted import *
from scala.quoted.runtime.impl import QuotesImpl, SpliceScope
from scala.quoted import Quotes
from scala.util.control import NonFatal
from java.lang.reflect import InvocationTargetException

object MacroAnnotations:
    from tpd import *

    extension (annot: Annotation):
        def isMacroAnnotation(using Context): Boolean =
            annot.symbol.exists and annot.tree.symbol.maybeOwner.derivesFrom(defn.MacroAnnotationClass)
        """ Is this an annotation that implements `scala.annation.MacroAnnotation`"""

    extension (sym: Symbol):
        def hasMacroAnnotation(using Context): Boolean =
            sym.getAnnotation(defn.MacroAnnotationClass).isDefined
        """ Is this symbol annotated with an annotation that implements `scala.annation.MacroAnnotation`"""

    def expandAnnotations(tree: MemberDef, companion: Option[MemberDef])(using Context): (List[MemberDef], Option[MemberDef]) =
        """ Expands every macro annotation that is on this tree.
            Returns a list with transformed definition and any added definitions.
        """
        if not tree.symbol.hasMacroAnnotation: (List(tree), companion)
        else if tree.symbol.`is`(ModuleVal):
            # only module classes are transformed
            (List(tree), companion)
        else if tree.symbol.isType and not tree.symbol.isClass:
            report.error("macro annotations are not supported on type", tree)
            (List(tree), companion)
        else:
            debug.println(i"Expanding macro annotations of:\n{tree}")
            val macroInterpreter = new Interpreter(tree.srcPos, MacroClassLoader.fromContext)
            val prefixedTrees = List.newBuilder[MemberDef]
            # Apply all macro annotation to `tree` and collect new definitions in order
            val unprocessed = (tree, companion, List.empty[MemberDef])
            val (transformedTree, transformedCompanion, suffixed) =
                tree.symbol.annotations.foldLeft(unprocessed): (lastResult, annot) =>
                    if annot.isMacroAnnotation:
                        val (tree, companion, suffixed) = lastResult
                        debug.println(i"Expanding macro annotation: {annot}")
                        # Interpret call to `new myAnnot(..).transform(using <Quotes>)(<tree>, <companion>)`
                        val (transformedTrees, transformedCompanion) = callMacro(macroInterpreter, tree, companion, annot)
                        # Establish the trees order and check the integrity of the trees
                        match transformedTrees.span(_.symbol != tree.symbol):
                        case (newPrefixed, newTree :: newSuffixed):
                            # Check the integrity of the generated trees
                            for prefixedTree in newPrefixed: checkMacroDef(prefixedTree, tree, annot)
                            for suffixedTree in newSuffixed: checkMacroDef(suffixedTree, tree, annot)
                            for tcompanion in transformedCompanion:
                                TreeChecker.checkMacroGeneratedTree(companion.get, tcompanion)
                            TreeChecker.checkMacroGeneratedTree(tree, newTree)
                            prefixedTrees ++= newPrefixed
                            (newTree, transformedCompanion, newSuffixed ::: suffixed)
                        case (_, Nil):
                            report.error(
                                i"Transformed tree for {tree.symbol} was not return by `({annot.tree}).transform(..)` during macro expansion",
                                annot.tree.srcPos
                            )
                            lastResult
                    else: lastResult
            # Complete the list of transformed/generated definitions
            val result = prefixedTrees.result() ::: transformedTree :: suffixed
            debug.println(result.map(_.show).mkString("expanded to:\n", "\n", ""))
            (result, transformedCompanion)
    end expandAnnotations

    private def callMacro(interpreter: Interpreter, tree: MemberDef, companion: Option[MemberDef], annot: Annotation)(using Context): (List[MemberDef], Option[MemberDef]) =
        """ Interpret the code `new annot(..).transform(using <Quotes(ctx)>)(<tree>, <companion>)`"""
        # TODO: Remove when scala.annotation.MacroAnnotation is no longer experimental
        from scala.reflect.Selectable import reflectiveSelectable
        type MacroAnnotation = {_: AnyRef with def transform(using Quotes)(tree: Object #[Erased type of quotes.reflect.Definition]#, companion: Option[Object #[Erased type of quotes.reflect.Definition]#]): List[MemberDef #[quotes.refelct.Definition known to be MemberDef in QuotesImpl]#]}
        # Interpret macro annotation instantiation `new myAnnot(..)`
        # TODO: Make this error handling stronger (no error handling at the moment)
        val annotInstance = interpreter.interpret[MacroAnnotation](annot.tree).get
        # TODO: Remove when scala.annaotaion.MacroAnnotation is no longer experimental
        assert:
            annotInstance.getClass.getClassLoader.loadClass("scala.annotation.MacroAnnotation").isInstance:
                annotInstance

        val quotes =
            QuotesImpl()(using local:
                SpliceScope.contextWithNewSpliceScope(tree.symbol.sourcePos)(using MacroExpansion.context(tree)).withOwner:
                    tree.symbol.owner)

        try:
            val result = annotInstance.transform(using quotes)(tree, companion)
            # Process the result based on if the companion was present or not
            # The idea is that we try to find a transformation of the companion if we do provide one
            match companion.map(_.symbol):
            case `None`: (result, companion)
            case Some(companionSym):
                match result.partition(_.symbol == companionSym):
                case (Nil, result): (result, companion)  # companion didn't change
                case (newCompanion :: Nil, result): (result, Some(newCompanion))
                case (_, result):
                    report.error(
                        i"Transformed companion for {tree.symbol} was returned more than once by `({annot.tree}).transform(..)` during macro expansion",
                        annot.tree
                    )
                    (result, companion)
        except InvocationTargetException as ex0:
            match ex0.getCause:
            # TODO: Replace this case when scala.annotation.MacroAnnotation is no longer experimental and reflectiveSelectable is not used
            #       Replace this case with the nested cases.

            case (ex: CompilationUnit.SuspendException): raise ex
            case (ex: scala.quoted.runtime.StopMacroExpansion):
                if not ctx.reporter.hasErrors:
                    report.error(
                        "Macro expansion was aborted by the macro without any errors reported. Macros should issue errors to end-users when aborting a macro expansion with StopMacroExpansion.",
                        annot.tree
                    )
                (List(tree), companion)
            case Interpreter.MissingClassValidInCurrentRun(sym, origin):
                Interpreter.suspendOnMissing(sym, origin, annot.tree)
            # We're dealing with user-thrown things here, so we must use NonFatal to catch anything realistic,
            # including `Error`s like `NotImplementedError`
            case NonFatal(ex):
                val stack0 = ex.getStackTrace.takeWhile(_.getClassName != self.getClass().getName())
                val stack = stack0.take(1 + stack0.lastIndexWhere(_.getMethodName == "transform"))

                val msg =
                    em"Failed to evaluate macro annotation '{annot}'.\n                  |  Caused by {ex.getClass}: {if (ex.getMessage == None): "" else: ex.getMessage}\n                  |    {stack.mkString("\n    ")}\n                  |"

                report.error(msg, annot.tree)
                (List(tree), companion)
            case _: raise ex0
    end callMacro

    private def checkMacroDef(newTree: DefTree, annotatedTree: Tree, annot: Annotation)(using Context) =
        """ Check that this tree can be added by the macro annotation"""
        TreeChecker.checkMacroGeneratedTree(annotatedTree, newTree)
        val sym = newTree.symbol
        val annotated = annotatedTree.symbol
        if sym.isType and not sym.isClass:
            report.error(i"macro annotation cannot return a `type`. {annot} tried to add {sym}", annot.tree)
        else if sym.owner != annotated.owner and not (annotated.owner.isPackageObject and (sym.isClass or sym.`is`(Module)) and sym.owner == annotated.owner.owner):
            report.error(
                i"macro annotation {annot} added {sym} with an inconsistent owner. Expected it to be owned by {annotated.owner} but was owned by {sym.owner}.",
                annot.tree
            )
        else if annotated.isClass and annotated.owner.`is`(Package) #[&& !sym.isClass]#:
            report.error(
                i"macro annotation can not add top-level {sym.showKind}. {annot} tried to add {sym}.",
                annot.tree
            )
    end checkMacroDef

    def enterMissingSymbols(tree: MemberDef, phase: DenotTransformer)(using Context) =
        """ Enter the symbols generated by MacroAnnotations"""
        new TreeTraverser:
            def traverse(tree: tpd.Tree)(using Context): Unit =
                match tree:
                case TypeDef(_, template: Template) as tdef:
                    val isSymbolInDecls = atNextPhase(tdef.symbol.asClass.info.decls.toList.toSet)
                    for tree in template.body:
                        if tree.isDef:
                            if tree.symbol.owner != tdef.symbol:
                                report.error(
                                    em"Macro added a definition with the wrong owner - {tree.symbol.owner} - {tdef.symbol} in {tree.source}",
                                    tree.srcPos
                                )
                            else if not isSymbolInDecls(tree.symbol): tree.symbol.enteredAfter(phase)
                    traverseChildren(tree)
                case _: traverseChildren(tree)
        .traverse(tree)
end MacroAnnotations
