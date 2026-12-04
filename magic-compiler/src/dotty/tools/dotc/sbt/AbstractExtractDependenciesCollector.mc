# package dotty.tools.dotc
# package sbt
from java.nio.file import Path
from java.util import EnumSet
from .dotty.tools.dotc.ast import tpd
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Decorators import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.NameOps import *
from .dotty.tools.dotc.core.Names import *
from .dotty.tools.dotc.core.StdNames import nme, str
from .dotty.tools.dotc.core.Phases import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Denotations import StaleSymbol
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.typer.Applications import *
from .dotty.tools.dotc.util import NoSourcePosition, SrcPos
from .dotty.tools import io, printOnAssertionError
from .dotty.tools.io import AbstractFile
from .xsbti import UseScope
from .xsbti.api import DependencyContext
from .xsbti.api.DependencyContext import *
from scala.jdk.CollectionConverters import *
from scala.collection import mutable
from scala.io import Codec

trait AbstractExtractDependenciesCollector(rec: DependencyRecorder) extends tpd.TreeTraverser:
    """ Extract the dependency information of a compilation unit.

        To understand why we track the used names see the section "Name hashing
        algorithm" in http://www.scala-sbt.org/0.13/docs/Understanding-Recompilation.html
        To understand why we need to track dependencies introduced by inheritance
        specially, see the subsection "Dependencies introduced by member reference and
        inheritance" in the "Name hashing algorithm" section.
    """
    private val thisTreeTraverser: {self} = self
    from .tpd import *

    private def addMemberRefDependency(sym: Symbol)(using Context): Unit =
        if (not ignoreDependency(sym)):
            rec.addUsedName(sym)
            # packages have class symbol. Only record them as used names but not dependency
            if (not sym.`is`(Package)):
                enclOrModuleClass = if (sym.`is`(ModuleVal)): sym.moduleClass else: sym.enclosingClass
                assert(enclOrModuleClass.isClass, s"{enclOrModuleClass}, {sym}")
                rec.addClassDependency(enclOrModuleClass, DependencyByMemberRef)

    private def addInheritanceDependencies(tree: Closure)(using Context): Unit =
        # If the tpt is empty, this is a non-SAM lambda, so no need to register
        # an inheritance relationship.
        if not tree.tpt.isEmpty:
            rec.addClassDependency(tree.tpt.tpe.classSymbol, LocalDependencyByInheritance)

    private def addInheritanceDependencies(tree: Template)(using Context): Unit =
        if (tree.parents.nonEmpty):
            depContext = depContextOf(tree.symbol.owner)
            for parent in tree.parents: rec.addClassDependency(parent.tpe.classSymbol, depContext)

    # Only reference DependencyByMacroExpansion if it an be found on the classpath,
    # as it was added later to the zinc.apiinfo DependencyContext enum
    # e.g. pre 1.10.x sbt would throw java.lang.NoSuchFieldError errors here
    open lazy val allowsDependencyByMacroExpansion =
        classOf[DependencyContext].getFields().exists(_.getName() == "DependencyByMacroExpansion")

    private def addMacroDependency(trees: List[Tree])(using Context): Unit =
        if (allowsDependencyByMacroExpansion):
            traverser =
                new TypeDependencyTraverser:
                    def addDependency(symbol: Symbol) =
                        if (not ignoreDependency(symbol)):
                            enclOrModuleClass = if (symbol.`is`(ModuleVal)): symbol.moduleClass else: symbol.enclosingClass
                            assert(enclOrModuleClass.isClass, s"{enclOrModuleClass}, {symbol}")
                            rec.addClassDependency(enclOrModuleClass, DependencyByMacroExpansion)

            trees.foreach(tree => traverser.traverse(tree.tpe))

    private def depContextOf(cls: Symbol)(using Context): DependencyContext =
        if cls.isLocal: LocalDependencyByInheritance else: DependencyByInheritance

    # e.g. java.lang.Object companion object
    private def ignoreDependency(sym: Symbol)(using Context) =
        try:
            not sym.exists or sym.isAbsent(canForce = False) or #[ ignore dependencies that have a symbol but do not exist. ]# sym.isEffectiveRoot or sym.isAnonymousFunction
            or sym.isAnonymousClass
        except StaleSymbol as ex:
            # can happen for constructor proxies. Test case is pos-macros/i13532.
            True

    #[protected]# open def recordInlineCallArgs(tree: Tree)(using Context) =
        match tree:
        case TypeApply(fun, args) if fun.symbol.`is`(Inline): addMacroDependency(args)
        case _: ()

    #[protected]# open def recordTree(tree: Tree)(using Context): Unit =
        match tree:
        case Match(selector, _): addPatMatDependency(selector.tpe)
        case Import(expr, selectors):
            def lookupImported(name: Name) = expr.tpe.member(name).symbol

            def addImported(name: Name) =
                # importing a name means importing both a term and a type (if they exist)
                addMemberRefDependency(lookupImported(name.toTermName))
                addMemberRefDependency(lookupImported(name.toTypeName))

            for sel in selectors:
                if not sel.isWildcard:
                    addImported(sel.name)
                    if sel.rename != sel.name: rec.addUsedRawName(sel.rename)
        case Export(expr, selectors) as exp:
            dep = expr.tpe.classSymbol
            if dep.exists and selectors.exists(_.isWildcard):
                # If an export is a wildcard, that means that the enclosing class
                # has forwarders to all the applicable signatures in `dep`,
                # those forwarders will cause member/type ref dependencies to be
                # recorded. However, if `dep` adds more members with new names,
                # there has been no record that the enclosing class needs to
                # recompile to capture the new members. We add an
                # inheritance dependency in the presence of wildcard exports
                # to ensure all new members of `dep` are forwarded to.
                depContext = depContextOf(ctx.owner.lexicallyEnclosingClass)
                rec.addClassDependency(dep, depContext)
        case (t: TypeTree): addTypeDependency(t.tpe)
        case (ref: RefTree):
            addMemberRefDependency(ref.symbol)
            addTypeDependency(ref.tpe)
        case (t: Closure): addInheritanceDependencies(t)
        case (t: Template): addInheritanceDependencies(t)
        case UnApply(fun, _, _):
            # PatternMatcher (which runs after this phase) lowers case-class patterns
            # to direct product-selector calls (_1, _2, …) or case-accessor calls.
            # Those calls are never present in the typed tree seen here, so they would
            # not normally be recorded as used names.

            # Always record both unapply and unapplySeq on the extractor so that adding
            # one alongside the other triggers recompilation.  The typer tries unapply
            # first and falls back to unapplySeq (see trySelectUnapply); if the set of
            # available methods changes the winner can change.  The class dependency on
            # the extractor owner is already established by traversal of `fun`.
            rec.addUsedRawName(nme.unapply)
            rec.addUsedRawName(nme.unapplySeq)
            # For a *synthetic* case-class unapply (`def unapply(x: C): C = x`), record
            # the primary constructor of C.  Its zinc-mangled name (`C;init;`) encodes
            # the full parameter list: any change to parameter types, arity, or names
            # changes the name hash and triggers recompilation.
            linkedCls = fun.symbol.owner.linkedClass
            if fun.symbol.`is`(Synthetic) and linkedCls.`is`(Case):
                addMemberRefDependency(linkedCls.primaryConstructor)
            else:
                # For other extractors that return a product type, record the _N selectors
                # so that return-type changes trigger recompilation.  Also record the
                # selector one past the current arity (_N+1) so that a new member being
                # added to the product type is detected.  The class dependency needed to
                # make that raw-name watch effective is established by the selector loop.
                selectors = productSelectors(fun.tpe.widen.finalResultType)
                selectors.foreach(addMemberRefDependency)
                if selectors.nonEmpty: rec.addUsedRawName(nme.selectorName(selectors.length))
        case _: ()

    private val scratchSeen = new util.EqHashSet[Symbol | Type](128)
    """Reused EqHashSet, safe to use as each TypeDependencyTraverser is used atomically
       Avoid cycles by remembering both the types (testcase:
       tests/run/enum-values.scala) and the symbols of named types (testcase:
       tests/pos-java-interop/i13575) we've seen before.
    """

    private abstract class TypeDependencyTraverser(using Context) extends TypeTraverser():
        """ Traverse a used type and record all the dependencies we need to keep track
            of for incremental recompilation.

            As a motivating example, given a type `T` defined as:

              type T >: L <: H
              type L <: A1
              type H <: B1
              class A1 extends A0
              class B1 extends B0

            We need to record a dependency on `T`, `L`, `H`, `A1`, `B1`. This is
            necessary because the API representation that `ExtractAPI` produces for
            `T` just refers to the strings "L" and "H", it does not contain their API
            representation. Therefore, the name hash of `T` does not change if for
            example the definition of `L` changes.

            We do not need to keep track of superclasses like `A0` and `B0` because
            the API representation of a class (and therefore its name hash) already
            contains all necessary information on superclasses.

            A natural question to ask is: Since traversing all referenced types to
            find all these names is costly, why not change the API representation
            produced by `ExtractAPI` to contain that information? This way the name
            hash of `T` would change if any of the types it depends on change, and we
            would only need to record a dependency on `T`. Unfortunately there is no
            simple answer to the question "what does T depend on?" because it depends
            on the prefix and `ExtractAPI` does not compute types as seen from every
            possible prefix, the documentation of `ExtractAPI` explains why.

            The tests in sbt `types-in-used-names-a`, `types-in-used-names-b`,
            `as-seen-from-a` and `as-seen-from-b` rely on this.
        """
        #[protected]# def addDependency(symbol: Symbol): Unit
        scratchSeen.clear(resetToInitial = False)

        def traverse(tp: Type): Unit =
            if scratchSeen.add(tp):
                match tp:
                case (tp: NamedType):
                    sym = tp.symbol
                    if not sym.`is`(Package) and scratchSeen.add(sym):
                        addDependency(sym)
                        if not sym.isClass: traverse(tp.info)
                        traverse(tp.prefix)
                case (tp: ThisType): traverse(tp.underlying)
                case (tp: ConstantType): traverse(tp.underlying)
                case (tp: ParamRef): traverse(tp.underlying)
                case _: traverseChildren(tp)

    open def addTypeDependency(tpe: Type)(using Context): Unit =
        traverser =
            new TypeDependencyTraverser:
                def addDependency(symbol: Symbol) = addMemberRefDependency(symbol)

        traverser.traverse(tpe)

    open def addPatMatDependency(tpe: Type)(using Context): Unit =
        traverser =
            new TypeDependencyTraverser:
                def addDependency(symbol: Symbol) =
                    if (not ignoreDependency(symbol) and symbol.`is`(Sealed)):
                        rec.addUsedName(symbol, includeSealedChildren = True)

        traverser.traverse(tpe)
