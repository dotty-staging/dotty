# package dotty.tools
# package dotc
# package interactive
from scala.collection import *
from .ast import NavigateAST, Trees, tpd, untpd
from .core import *
from .core.TypeErrors import CyclicReference, TypeError
from .Decorators import *
from .ContextOps import *
from .Contexts import *
from .Flags import *
from .Names import *
from .NameOps import *
from .Symbols import *
from .Trees import *
from .Types import *
from .util.Spans import *
from .util import SourceFile
from .util import SourcePosition

object Interactive:
    """ High-level API to get information out of typed trees, designed to be used by IDEs.

        @see `InteractiveDriver` to get typed trees from code.
    """
    from .ast.tpd import *

    object Include:
        case class Set #[private[Include]]# (bits: Int) extends AnyVal:
            def |(that: Set): Set = Set(bits | that.bits)
            def `except`(that: Set): Set = Set(bits & ~that.bits)
            def isEmpty: Boolean = bits == 0
            def isOverridden: Boolean = (bits & overridden.bits) != 0
            def isOverriding: Boolean = (bits & overriding.bits) != 0
            def isReferences: Boolean = (bits & references.bits) != 0
            def isDefinitions: Boolean = (bits & definitions.bits) != 0
            def isLinkedClass: Boolean = (bits & linkedClass.bits) != 0
            def isImports: Boolean = (bits & imports.bits) != 0
            def isLocal: Boolean = (bits & local.bits) != 0

        val empty: Set = Set(0)
        """ The empty set"""

        val overridden: Set = Set(1 << 0)
        """ Include trees whose symbol is overridden by `sym`"""

        val overriding: Set = Set(1 << 1)
        """ Include trees whose symbol overrides `sym`"""

        val references: Set = Set(1 << 2)
        """ Include references"""

        val definitions: Set = Set(1 << 3)
        """ Include definitions"""

        val linkedClass: Set = Set(1 << 4)
        """ Include `sym.linkedClass"""

        val imports: Set = Set(1 << 5)
        """ Include imports in the results"""

        val local: Set = Set(1 << 6)
        """ Include local symbols, inspect local trees"""

        val all: Set = Set(~0)
        """ All the flags"""

    def isDefinition(tree: Tree): Boolean =
        """ Does this tree define a symbol ?"""
        tree.isInstanceOf[NamedDefTree]

    def matchSymbol(tree: Tree, sym: Symbol, include: Include.Set)(using Context): Boolean =
        """ Check if `tree` matches `sym`.
            This is the case if the symbol defined by `tree` equals `sym`,
            or the source symbol of tree equals sym,
            or `include` is `overridden`, and `tree` is overridden by `sym`,
            or `include` is `overriding`, and `tree` overrides `sym`.
        """
        def overrides(sym1: Symbol, sym2: Symbol) =
            sym1.owner.derivesFrom(sym2.owner) and sym1.overriddenSymbol(sym2.owner.asClass) == sym2

        sym == tree.symbol or sym.exists and sym == tree.symbol.sourceSymbol or sym.exists and sym.sourceSymbol == tree.symbol
        or not include.isEmpty and sym.name == tree.symbol.name and sym.maybeOwner != tree.symbol.maybeOwner and (include.isOverridden and overrides(sym, tree.symbol) or include.isOverriding and overrides(tree.symbol, sym))

    def namedTrees(trees: List[SourceTree], include: Include.Set, sym: Symbol)(using Context): List[SourceTree] =
        """ Find named trees with a non-empty position whose symbol match `sym` in `trees`.

            Note that nothing will be found for symbols not defined in source code,
            use `sourceSymbol` to get a symbol related to `sym` that is defined in
            source code.
        """
        if (not sym.exists): Nil else: namedTrees(trees, include, matchSymbol(_, sym, include))

    def namedTrees(trees: List[SourceTree], include: Include.Set, treePredicate: NameTree => Boolean = util.common.alwaysTrue)(using Context): List[SourceTree] =
        """ Find named trees with a non-empty position satisfying `treePredicate` in `trees`.

            @param trees         The trees to inspect.
            @param include       Whether to include references, definitions, etc.
            @param treePredicate An additional predicate that the trees must match.
            @return The trees with a non-empty position satisfying `treePredicate`.
        """
        safely:
            buf = new mutable.ListBuffer[SourceTree]

            def traverser(source: SourceFile) =
                new untpd.TreeTraverser:
                    private def handle(utree: untpd.NameTree): Unit =
                        tree = utree.asInstanceOf[tpd.NameTree]
                        if (tree.symbol.exists and tree.name != StdNames.nme.ERROR and not tree.symbol.`is`(Synthetic) and not tree.symbol.isPrimaryConstructor and tree.span.exists and not tree.span.isZeroExtent and (include.isReferences or isDefinition(tree)) and treePredicate(tree)):
                            buf += SourceTree(tree, source)

                    override def traverse(tree: untpd.Tree)(using Context) =
                        match tree:
                        case (imp: untpd.Import) if include.isImports and tree.hasType:
                            tree = imp.asInstanceOf[tpd.Import]
                            selections = tpd.importSelections(tree)
                            traverse(imp.expr)
                            selections.foreach(traverse)
                        case (utree: untpd.ValOrDefDef) if tree.hasType:
                            handle(utree)
                            if (include.isLocal): traverseChildren(tree)
                        case (utree: untpd.NameTree) if tree.hasType:
                            handle(utree)
                            traverseChildren(tree)
                        case (tree: untpd.Inlined): traverse(tree.call)
                        case _: traverseChildren(tree)

            trees.foreach(t => traverser(t.source).traverse(t.tree))
            buf.toList

    def findTreesMatching(trees: List[SourceTree], includes: Include.Set, symbol: Symbol, predicate: NameTree => Boolean = util.common.alwaysTrue)(using Context): List[SourceTree] =
        """Find trees that match `symbol` in `trees`.

           @param trees     The trees to inspect.
           @param includes  Whether to include references, definitions, etc.
           @param symbol    The symbol for which we want to find references.
           @param predicate An additional predicate that the trees must match.
        """
        linkedSym = symbol.linkedClass

        val fullPredicate: NameTree => Boolean =
            tree =>
                (includes.isDefinitions or not Interactive.isDefinition(tree)) and (Interactive.matchSymbol(tree, symbol, includes) or (includes.isLinkedClass and linkedSym.exists and Interactive.matchSymbol(tree, linkedSym, includes)))
                and predicate(tree)

        namedTrees(trees, includes, fullPredicate)

    def pathTo(trees: List[SourceTree], pos: SourcePosition)(using Context): List[Tree] =
        """ The reverse path to the node that closest encloses position `pos`,
            or `Nil` if no such path exists. If a non-empty path is returned it starts with
            the tree closest enclosing `pos` and ends with an element of `trees`.

            Note that if the given `pos` points out places for incomplete parses,
            this method returns `errorTermTree` (`Literal(Consotant(null)`).

            @see https://github.com/scala/scala3/issues/15294
        """
        pathTo(trees.map(_.tree), pos.span)

    def pathTo(tree: Tree, span: Span)(using Context): List[Tree] = pathTo(List(tree), span)

    private def pathTo(trees: List[Tree], span: Span)(using Context): List[Tree] =
        if (trees.exists(_.span.contains(span))):
            NavigateAST.pathTo(span, trees, skipZeroExtent = True).collect:
                case (t: untpd.Tree): t
            .dropWhile(not _.hasType).asInstanceOf[List[tpd.Tree]]
        else: Nil

    def contextOfStat(stats: List[Tree], stat: Tree, exprOwner: Symbol, ctx: Context): Context =
        match stats:
        case Nil: ctx
        case first :: _ if first `eq` stat: ctx.exprContext(stat, exprOwner)
        case (imp: Import) :: rest:
            contextOfStat(rest, stat, exprOwner, ctx.importContext(imp, inContext(ctx)(imp.symbol)))
        case _ :: rest: contextOfStat(rest, stat, exprOwner, ctx)

    def contextOfPath(path: List[Tree])(using Context): Context =
        match path:
        case Nil | _ :: Nil: ctx.fresh
        case nested :: encl :: rest:
            outer = contextOfPath(encl :: rest)
            try:
                match encl:
                case PackageDef(pkg, stats) as tree if tree.symbol.exists:
                    if (nested `eq` pkg): outer
                    else: contextOfStat(stats, nested, pkg.symbol.moduleClass, outer.packageContext(tree, tree.symbol))
                case (tree: DefDef) if tree.symbol.exists:
                    localCtx = outer.localContext(tree, tree.symbol).setNewScope
                    for params in tree.paramss:
                        for param in params: localCtx.enter(param.symbol)
                    # Note: this overapproximates visibility a bit, since value parameters are only visible
                    # in subsequent parameter sections
                    localCtx
                case (tree: MemberDef): if (tree.symbol.exists): outer.localContext(tree, tree.symbol) else: outer
                case Block(stats, expr) as tree:
                    localCtx = outer.localContext(tree, outer.owner).setNewScope
                    stats.foreach:
                        case (stat: MemberDef): localCtx.enter(stat.symbol)
                        case _: ()
                    contextOfStat(stats, nested, localCtx.owner, localCtx)
                case CaseDef(pat, _, _) as tree:
                    localCtx = outer.localContext(tree, outer.owner).setNewScope
                    pat.foreachSubTree:
                        case (bind: Bind): localCtx.enter(bind.symbol)
                        case _: ()
                    localCtx
                case Template(constr, _, _self_, _) as tree:
                    if ((constr :: _self_ :: tree.parentsOrDerived).contains(nested)): outer
                    else: contextOfStat(tree.body, nested, tree.symbol, outer.inClassContext(_self_.symbol))
                case _: outer
            except CyclicReference as ex: outer

    def resolveTypedOrUntypedPath(tpdPath: List[Tree], pos: SourcePosition)(using Context): List[untpd.Tree] =
        """ Some information about the trees is lost after Typer such as Extension method construct
            is expanded into methods. In order to support completions in those cases
            we have to rely on untyped trees and only when types are necessary use typed trees.
        """
        lazy val untpdPath: List[untpd.Tree] =
            NavigateAST.pathTo(pos.span, List(ctx.compilationUnit.untpdTree), True).collect:
                case (untpdTree: untpd.Tree): untpdTree

        match tpdPath:
        case (_: Bind) :: _: tpdPath
        case (_: untpd.TypTree) :: _: tpdPath
        case _: untpdPath

    def isImportedByDefault(sym: Symbol)(using Context): Boolean =
        """ https://scala-lang.org/files/archive/spec/3.4/02-identifiers-names-and-scopes.html
           import java.lang.*
           {
             import scala.*
             {
               import Predef.*
               { /* source */ }
             }
           }
        """
        owner = sym.effectiveOwner
        owner == defn.ScalaPredefModuleClass or owner == defn.ScalaPackageClass
        or owner == defn.JavaLangPackageClass

    private[interactive] def safely[T](op: => List[T]): List[T] =
        try: op
        except TypeError as ex: Nil
