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

open class DependencyRecorder:
    """ Record dependencies using `addUsedName`/`addClassDependency` and inform Zinc using `sendToZinc()`.

        Note: As an alternative design choice, we could directly call the appropriate
        callback as we record each dependency, this way we wouldn't need to record
        them locally and we could get rid of `sendToZinc()`, but this may be less
        efficient since it would mean calling `classNameAsString` on each call
        to `addUsedName` rather than once per class.
    """
    from .ExtractDependencies import *

    open def foundDeps: util.ReadOnlyMap[Symbol, FoundDepsInClass] = _foundDeps
    """ A map from a non-local class to the names and classes it uses, this does not include
        names which are only defined and not referenced.
    """

    open def addUsedName(sym: Symbol, includeSealedChildren: Boolean = False)(using Context): Unit =
        """ Record a reference to the name of `sym` from the current non-local
            enclosing class.

            @param includeSealedChildren  See documentation of `addUsedRawName`.
        """
        addUsedRawName(sym.zincMangledName, includeSealedChildren)

    open def addUsedRawName(name: Name, includeSealedChildren: Boolean = False)(using Context): Unit =
        """ Record a reference to `name` from the current non-local enclosing class (aka, "from class").

            Most of the time, prefer to use `addUsedName` which takes
            care of name mangling.

            Zinc will use this information to invalidate the current non-local
            enclosing class if something changes in the set of definitions named
            `name` among the possible dependencies of the from class.

            @param includeSealedChildren  If true, the addition or removal of children
                                          to a sealed class called `name` will also
                                          invalidate the from class.
                                          Note that this only has an effect if zinc's
                                          `IncOptions.useOptimizedSealed` is enabled,
                                          otherwise the addition or removal of children
                                          always lead to invalidation.

            TODO: If the compiler reported to zinc all usages of
            `SymDenotation#{children,sealedDescendants}` (including from macro code),
            we should be able to turn `IncOptions.useOptimizedSealed` on by default
            safely.
        """
        lastFoundCache = resolveDependencyFromClass
        if (lastFoundCache != None): lastFoundCache.recordName(name, includeSealedChildren)

    # The two possible value of `UseScope`. To avoid unnecessary allocations,
    # we use vals here, but that means we must be careful to never mutate these sets.
    private val DefaultScopes = EnumSet.of(UseScope.Default)
    private val PatMatScopes = EnumSet.of(UseScope.Default, UseScope.PatMatTarget)

    class FoundDepsInClass:
        """ An object that maintain the set of used names and class dependencies from within a class"""
        private val _names = mutable.Map.empty[Name, {DefaultScopes} | {PatMatScopes}]
        """ Each key corresponds to a name used in the class. To understand the meaning
            of the associated value, see the documentation of parameter `includeSealedChildren`
            of `addUsedRawName`.
        """

        private val _classes = util.EqHashMap[Symbol, EnumSet[DependencyContext]]()
        """ Each key corresponds to a class dependency used in the class."""

        def addDependency(fromClass: Symbol, context: DependencyContext): Unit =
            set = _classes.getOrElseUpdate(fromClass, EnumSet.noneOf(classOf[DependencyContext]))
            set.add(context)

        def classes: Iterator[(Symbol, EnumSet[DependencyContext])] = _classes.iterator
        def names: Iterator[(Name, EnumSet[UseScope])] = _names.iterator

        private[DependencyRecorder] def recordName(name: Name, includeSealedChildren: Boolean): Unit =
            if (includeSealedChildren): _names(name) := PatMatScopes
            else: _names.getOrElseUpdate(name, DefaultScopes)

        def namesString: String =
            builder = new StringBuilder
            sortedNames = names.iterator.map((name, scopes) => (name.mangledString, scopes)).toList.sortBy(_._1)
            sortedNames.foreach:
                case (mangledName, scopes):
                    builder.append(mangledName)
                    builder.append(" in [")
                    scopes.forEach(scope => builder.append(scope.toString))
                    builder.append("]")
                    builder.append(", ")
            builder.toString()

        def classesString: String =
            builder = new StringBuilder
            sortedClasses = names.iterator.map((clazz, scopes) => (clazz.toString, scopes)).toList.sortBy(_._1)
            sortedClasses.foreach:
                case (clazzName, scopes):
                    builder.append(clazzName)
                    builder.append(" in [")
                    scopes.forEach(scope => builder.append(scope.toString))
                    builder.append("]")
                    builder.append(", ")
            builder.toString()

    open def addClassDependency(toClass: Symbol, context: DependencyContext)(using Context): Unit =
        """ Record a dependency to the class `to` in a given `context`
            from the current non-local enclosing class.
        """
        lastFoundCache = resolveDependencyFromClass
        if (lastFoundCache != None): lastFoundCache.addDependency(toClass, context)

    private val _foundDeps = new util.EqHashMap[Symbol, FoundDepsInClass]

    open def sendToZinc()(using Context): Unit =
        """ Send the collected dependency information to Zinc and clear the local caches."""
        if ctx.settings.YdumpSbtInc.value: dumpInc()
        ctx.withIncCallback: cb =>
            siblingClassfiles = mutable.Map.empty[AbstractFile, Path]
            _foundDeps.iterator.foreach:
                case (clazz, foundDeps):
                    className = classNameAsString(clazz)
                    foundDeps.names.foreach((usedName, scopes) => cb.usedName(className, usedName.toString, scopes))
                    for (toClass, deps) in foundDeps.classes:
                        for dep in deps.asScala: recordClassDependency(cb, clazz, toClass, dep, siblingClassfiles)
        clear()

    private def dumpInc()(using Context): Unit =
        """ Write the dependencies to a `.inc` file next to the source, for `-Ydump-sbt-inc`."""
        ctx.compilationUnit.source.jfile.ifPresent: jpath =>
            sortedDeps =
                _foundDeps.iterator.map:
                    case (clazz, found): (clazz.toString, found)
                .toList.sortBy(_._1)

            pw =
                io.File(jpath.toPath)(using Codec.UTF8).changeExtension(io.FileExtension.Inc).toFile.printWriter()

            try:
                pw.println("Used Names:")
                pw.println("===========")
                sortedDeps.foreach:
                    case (clazz, found): pw.println(s"{clazz}: {found.classesString}")
                pw.println()
                pw.println("Dependencies:")
                pw.println("=============")
                sortedDeps.foreach:
                    case (clazz, found): pw.println(s"{clazz}: {found.namesString}")
            finally: pw.close()

    open def clear(): Unit =
        """ Clear all state."""
        _foundDeps.clear()
        lastOwner := NoSymbol
        lastDepSource := NoSymbol
        lastFoundCache := None
        _responsibleForImports := NoSymbol

    private def recordClassDependency(cb: interfaces.IncrementalCallback, fromClass: Symbol, toClass: Symbol, depCtx: DependencyContext, siblingClassfiles: mutable.Map[AbstractFile, Path])(using Context): Unit =
        """ Handles dependency on given symbol by trying to figure out if represents a term
            that is coming from either source code (not necessarily compiled in this compilation
            run) or from class file and calls respective callback method.
        """
        fromClassName = classNameAsString(fromClass)
        sourceFile = ctx.compilationUnit.source

        def cachedSiblingClass(pf: AbstractFile): Path =
            """For a `.tasty` file, constructs a sibling class to the `jpath`.
               Does not validate if it exists as a real file.

               Because classpath scanning looks for tasty files first, `dep.fromClass` will be
               associated to a `.tasty` file. However Zinc records all dependencies either based on `.jar` or `.class` files,
               where classes are in directories on the filesystem.

               So if the dependency comes from an upstream `.tasty` file and it was not packaged in a jar, then
               we need to call this to resolve the classfile that will eventually exist at runtime.

               The way this works is that by the end of compilation analysis,
               we should have called `cb.generatedNonLocalClass` with the same class file name.

               FIXME: we still need a way to resolve the correct classfile when we split tasty and classes between
               different outputs (e.g. scala2-library-bootstrapped).
            """
            siblingClassfiles.getOrElseUpdate(pf, local:
                jpath = pf.jpath.nn
                moduleSuffix = if fromClass.`is`(Module): str.MODULE_SUFFIX else: ""
                jpath.getParent.resolve(jpath.getFileName.toString.stripSuffix(".tasty") + moduleSuffix + ".class")
            )

        def binaryDependency(path: Path, binaryClassName: String): Unit =
            cb.binaryDependency(path, binaryClassName, fromClassName, sourceFile, depCtx)

        depClass = toClass
        depFile = depClass.associatedFile
        if depFile != None:
            # Cannot ignore inheritance relationship coming from the same source (see sbt/zinc#417)
            def allowLocal = depCtx == DependencyByInheritance or depCtx == LocalDependencyByInheritance
            isTasty = depFile.ext.isTasty

            def processExternalDependency(): Unit =
                binaryClassName = depClass.binaryClassName
                match depFile.enclosing:
                case Some(archive) if archive.jpath != None: #[ The dependency comes from a JAR ]# binaryDependency(archive.jpath.nn, binaryClassName)
                case _ if depFile.jpath != None:
                    binaryDependency(if isTasty: cachedSiblingClass(depFile) else: depFile.jpath.nn, binaryClassName)
                case _:
                    internalError(
                        s"Ignoring dependency {depFile} of unknown class {depFile.getClass}",
                        fromClass.srcPos
                    )

            if isTasty or depFile.ext.isClass or depFile.ext.isSig: processExternalDependency()
            else if allowLocal or depFile != sourceFile.file:
                # We cannot ignore dependencies coming from the same source file because
                # the dependency info needs to propagate. See source-dependencies/trait-trait-211.
                toClassName = classNameAsString(depClass)
                cb.classDependency(toClassName, fromClassName, depCtx)

    private var lastOwner: Symbol | Null := None
    private var lastDepSource: Symbol | Null := None
    private var lastFoundCache: FoundDepsInClass | Null := None

    private def resolveDependencyFromClass(using Context): FoundDepsInClass | Null =
        """ The source of the dependency according to `nonLocalEnclosingClass`
            if it exists, otherwise fall back to `responsibleForImports`.

            This is backed by a cache which is invalidated when `ctx.owner` changes.
        """
        if (lastOwner != ctx.owner):
            lastOwner := ctx.owner
            source = nonLocalEnclosingClass
            fromClass = if (source.`is`(PackageClass)): responsibleForImports else: source
            if lastDepSource != fromClass:
                lastDepSource := fromClass
                lastFoundCache := _foundDeps.getOrElseUpdate(fromClass, new FoundDepsInClass)
        if lastDepSource != None and lastDepSource.nn.exists: lastFoundCache else: None

    private def nonLocalEnclosingClass(using Context): Symbol =
        """ The closest non-local enclosing class from `ctx.owner`."""
        var clazz := ctx.owner.enclosingClass
        var owner := clazz
        while (not owner.`is`(PackageClass)):
            if (owner.isTerm):
                clazz := owner.enclosingClass
                owner := clazz
            else: owner := owner.owner
        clazz

    private[dotc] var _responsibleForImports: Symbol | Null := None

    private def responsibleForImports(using Context): Symbol =
        """ Top level import dependencies are registered as coming from a first top level
            class/trait/object declared in the compilation unit. If none exists, issue a warning and return NoSymbol.
        """
        from .tpd import *

        def firstClassOrModule(tree: Tree) =
            acc =
                new TreeAccumulator[Symbol]:
                    def apply(x: Symbol, t: Tree)(using Context) =
                        match t:
                        case (typeDef: TypeDef): typeDef.symbol
                        case other: foldOver(x, other)

            acc(NoSymbol, tree)

        if (_responsibleForImports == None):
            tree = ctx.compilationUnit.tpdTree
            _responsibleForImports := firstClassOrModule(tree)
            if (not _responsibleForImports.nn.exists):
                report.warning(
                    "|No class, trait or object is defined in the compilation unit.\n                            |The incremental compiler cannot record the dependency information in such case.\n                            |Some errors like unused import referring to a non-existent class might not be reported.\n                            |".stripMargin,
                    tree.sourcePos
                )
        _responsibleForImports.nn
