# package dotty.tools
# package dotc
# package core
from java.io import IOException, File
from java.nio.channels import ClosedByInterruptException
from .dotty.tools.dotc.classpath import ClassPath, ClassRepresentation, PackageNameUtils
from .dotty.tools.io import AbstractFile
from .Contexts import *
from .Symbols import *
from .Flags import *
from .SymDenotations import *
from .Types import *
from .Scopes import *
from .Names import *
from .NameOps import *
from .StdNames import *
from .classfile import ClassfileParser
from .Decorators import *
from .util import NoSourcePosition, Stats
from .reporting import Diagnostic, Message, trace
from .ast import desugar
from .parsing.JavaParsers import OutlineJavaParser
from .parsing.Parsers import OutlineParser
from .dotty.tools.tasty import UnpickleException
from .dotty.tools.tasty.besteffort import BestEffortTastyHeaderUnpickler

object SymbolLoaders:
    from .ast.untpd import *

    trait SecondCompleter
    """ A marker trait for a completer that replaces the original
        Symbol loader for an unpickled root.
    """

    private def enterNew(owner: Symbol, member: Symbol, completer: SymbolLoader, scope: Scope = EmptyScope)(using Context): Symbol =
        comesFromScan = completer.isInstanceOf[SourcefileLoader]
        assert(
            comesFromScan or scope.lookup(member.name) == NoSymbol,
            s"{owner.fullName}.{member.name} already has a symbol"
        )
        owner.asClass.enter(member, scope)
        member

    def enterClass(owner: Symbol, name: PreName, completer: SymbolLoader, flags: FlagSet = EmptyFlags, scope: Scope = EmptyScope, privateWithin: Symbol = NoSymbol)(using Context): Symbol =
        """ Enter class with given `name` into scope of `owner`."""
        cls =
            newClassSymbol(
                owner,
                name.toTypeName.unmangleClassName.decode,
                flags,
                completer,
                privateWithin,
                compUnitInfo = completer.compilationUnitInfo
            )

        enterNew(owner, cls, completer, scope)

    def enterModule(owner: Symbol, name: PreName, completer: SymbolLoader, modFlags: FlagSet = EmptyFlags, clsFlags: FlagSet = EmptyFlags, scope: Scope = EmptyScope, privateWithin: Symbol = NoSymbol)(using Context): Symbol =
        """ Enter module with given `name` into scope of `owner`."""
        module =
            newModuleSymbol(
                owner,
                name.toTermName.decode,
                modFlags,
                clsFlags,
                (module, _) => completer.proxy.withDecls(newScope).withSourceModule(module),
                privateWithin,
                compUnitInfo = completer.compilationUnitInfo
            )

        enterNew(owner, module, completer, scope)
        enterNew(owner, module.moduleClass, completer, scope)

    def enterPackage(owner: Symbol, pname: TermName, completer: (TermSymbol, ClassSymbol) => PackageLoader)(using Context): Symbol =
        """ Enter package with given `name` into scope of `owner`
            and give them `completer` as type.
        """
        preExisting = owner.info.decls.lookup(pname)
        if (preExisting != NoSymbol):
            # Some jars (often, obfuscated ones) include a package and
            # object with the same name. Rather than render them unusable,
            # offer a setting to resolve the conflict one way or the other.
            # This was motivated by the desire to use YourKit probes, which
            # require yjp.jar at runtime. See SI-2089.
            if (ctx.settings.XtermConflict.value == "package" or ctx.mode.`is`(Mode.Interactive)):
                report.warning:
                    s"Resolving package/object name conflict in favor of package {preExisting.fullName}. The object will be inaccessible."
                owner.asClass.delete(preExisting)
            else if (ctx.settings.XtermConflict.value == "object"):
                report.warning:
                    s"Resolving package/object name conflict in favor of object {preExisting.fullName}.  The package will be inaccessible."
                return NoSymbol
            else if pname == nme.caps and owner == defn.ScalaPackageClass:
                # `scala.caps`` was an object until 3.6, it is a package from 3.7. Without special handling
                # this would cause a TypeError to be thrown below if a build has several versions of the
                # Scala standard library on the classpath. This was the case for 29 projects in OpenCB.
                # These projects should be updated. But until that's the case we issue a warning instead
                # of a hard failure.
                report.warning:
                    em"{owner} contains object and package with same name: {pname}.\n             |This indicates that there are several versions of the Scala standard library on the classpath.\n             |The build should be reconfigured so that only one version of the standard library is on the classpath."
                owner.info.decls.openForMutations.unlink(preExisting)
                owner.info.decls.openForMutations.unlink(preExisting.moduleClass)
            else:
                raise:
                    TypeError:
                        em"{owner} contains object and package with same name: {pname}\n             |one of them needs to be removed from classpath"
        newModuleSymbol(owner, pname, PackageCreationFlags, PackageCreationFlags, completer).entered

    def enterClassAndModule(owner: Symbol, name: PreName, completer: SymbolLoader, flags: FlagSet = EmptyFlags, scope: Scope = EmptyScope, privateWithin: Symbol = NoSymbol)(using Context): Unit =
        """ Enter class and module with given `name` into scope of `owner`
            and give them `completer` as type.
        """
        clazz = enterClass(owner, name, completer, flags, scope, privateWithin)

        module =
            enterModule(
                owner,
                name,
                completer,
                modFlags = flags.toTermFlags & RetainedModuleValFlags,
                clsFlags = flags.toTypeFlags & RetainedModuleClassFlags,
                scope = scope,
                privateWithin = privateWithin
            )

    def enterToplevelsFromSource(owner: Symbol, src: AbstractFile, scope: Scope = EmptyScope)(using Context): Unit =
        """ Enter all toplevel classes and objects in file `src` into package `owner`, provided
            they are in the right package. Issue a warning if a class or object is in the wrong
            package, i.e. if the file path differs from the declared package clause.

            All entered symbols are given a source completer of `src` as info.
        """
        if src.exists and not src.isDirectory:
            completer = new SourcefileLoader(src)
            filePath = owner.ownersIterator.takeWhile(not _.isRoot).map(_.name.toTermName).toList

            def addPrefix(pid: RefTree, path: List[TermName]): List[TermName] =
                match pid:
                case Ident(name: TermName): name :: path
                case Select(qual: RefTree, name: TermName): name :: addPrefix(qual, path)
                case _: path

            def enterScanned(unit: CompilationUnit)(using Context) =
                def checkPathMatches(path: List[TermName], what: String, tree: NameTree): Boolean =
                    # Ignore empty packages if necessary so we don't warn on top-level package objects
                    # (such as `package object scala` in the top-level "package.scala" of the standard library)
                    ok = filePath == path or filePath == path.filter(_ != nme.EMPTY_PACKAGE)
                    if (not ok):
                        report.warning(
                            i"{what} {tree.name} is in the wrong directory.\n                           |It was declared to be in package {path.reverse.mkString(".")}\n                           |But it is found in directory     {filePath.reverse.mkString(File.separator)}",
                            tree.srcPos.focus
                        )
                    ok

                def simpleDesugar(tree: Tree): Tree =
                    """ Run the subset of desugaring necessary to record the correct symbols"""
                    match tree:
                    case (tree: PackageDef): desugar.packageDef(tree)
                    case (tree: ModuleDef): desugar.packageModuleDef(tree)
                    case _: tree

                def traverse(tree: Tree, path: List[TermName]): Unit =
                    match simpleDesugar(tree):
                    case PackageDef(pid, body) as tree:
                        path1 = addPrefix(pid, path)
                        for stat in body: traverse(stat, path1)
                    case (tree: TypeDef) if tree.isClassDef:
                        if (checkPathMatches(path, "class", tree)):
                            # It might be a case class or implicit class,
                            # so enter class and module to be on the safe side
                            enterClassAndModule(owner, tree.name, completer, scope = scope)
                    case (tree: ModuleDef):
                        if (checkPathMatches(path, "object", tree)): enterModule(owner, tree.name, completer, scope = scope)
                    case _: ()

                traverse(
                    if (unit.isJava): new OutlineJavaParser(unit.source).parse() else: new OutlineParser(unit.source).parse(),
                    Nil
                )

            unit = CompilationUnit(ctx.getSource(src))
            enterScanned(unit)(using ctx.fresh.setCompilationUnit(unit))

    def binaryOnly(owner: Symbol, name: String)(using Context): Boolean =
        """ The package objects of scala and scala.reflect should always
            be loaded in binary if classfiles are available, even if sourcefiles
            are newer. Late-compiling these objects from source leads to compilation
            order issues.
            Note: We do a name-base comparison here because the method is called before we even
            have ReflectPackage defined.
        """
        name == nme.PACKAGE.toString
        and (owner.name == nme.scala or owner.name == nme.reflect and owner.owner.name == nme.scala)

    def initializeFromClassPath(owner: Symbol, classRep: ClassRepresentation)(using Context): Unit =
        """ Initialize toplevel class and module symbols in `owner` from class path representation `classRep`"""
        # module-info is a special class added by JPMS (Java 9+) that cannot be parsed like a normal class
        if classRep.name != "module-info":
            match ((classRep.binary, classRep.source): @unchecked):
            case (Some(bin), Some(src)) if needCompile(bin, src) and not binaryOnly(owner, classRep.name):
                if (ctx.settings.verbose.value):
                    report.inform("[symloader] picked up newer source file for " + src.path)
                enterToplevelsFromSource(owner, src)
            case (`None`, Some(src)):
                if (ctx.settings.verbose.value):
                    report.inform("[symloader] no class or tasty, picked up source file for " + src.path)
                enterToplevelsFromSource(owner, src)
            case (Some(bin), _):
                completer =
                    if bin.ext.isTasty or bin.ext.isBetasty: ctx.platform.newTastyLoader(bin)
                    else: ctx.platform.newClassLoader(bin)

                enterClassAndModule(owner, termName(classRep.name), completer)

    def needCompile(bin: AbstractFile, src: AbstractFile): Boolean =
        src.lastModified >= bin.lastModified

    open class PackageLoader(_sourceModule: TermSymbol, classPath: ClassPath) extends SymbolLoader:
        """ Load contents of a package"""
        open def compilationUnitInfo: CompilationUnitInfo | Null = None
        override open def sourceModule(using Context): TermSymbol = _sourceModule
        open def description(using Context): String = "package loader " + sourceModule.fullName
        private var enterFlatClasses: Option[() => Context ?=> Unit] := `None`
        Stats.record("package scopes")

        class PackageScope extends MutableScope(None, 0, 0):
            """ The scope of a package. This is different from a normal scope
                in that names of scope entries are kept in mangled form.
            """
            override def newScopeEntry(name: Name, sym: Symbol)(using Context): ScopeEntry =
                super.newScopeEntry(name.mangled, sym)

            override def lookupEntry(name: Name)(using Context): ScopeEntry | Null =
                mangled = name.mangled
                e = super.lookupEntry(mangled)
                if (e != None): e
                else if (isFlatName(mangled.toSimpleName) and enterFlatClasses.isDefined):
                    Stats.record("package scopes with flatnames entered")
                    enterFlatClasses.get()
                    lookupEntry(name)
                else: e

            override def ensureComplete()(using Context): Unit = for enter in enterFlatClasses: enter()
            override def newScopeLikeThis(): PackageScope = new PackageScope

        private[core] open val currentDecls: MutableScope = new PackageScope

        private def isFlatName(name: SimpleName): Boolean =
            idx = name.lastIndexOf(c'$', name.length - 2)
            idx >= 0
            and (idx + str.TOPLEVEL_SUFFIX.length + 1 != name.length or not name.endsWith(str.TOPLEVEL_SUFFIX))

        open def hasFlatName(classRep: ClassRepresentation): Boolean =
            """ Name of class contains `$`, excepted names ending in `$package`"""
            name = classRep.name
            idx = name.lastIndexOf(c'$', name.length - 2)
            idx >= 0
            and (idx + str.TOPLEVEL_SUFFIX.length + 1 != name.length or not name.endsWith(str.TOPLEVEL_SUFFIX))

        open def maybeModuleClass(classRep: ClassRepresentation): Boolean =
            classRep.name.nonEmpty and classRep.name.last == c'$'

        open def enterClasses(root: SymDenotation, packageName: String, flat: Boolean, forceAbsentCheck: Boolean = False)(using Context) =
            """ Enter classes from the classpath into the given package.

               @param root The package denotation to enter classes into
               @param packageName The name of the package
               @param flat Whether to enter flat names (nested classes with $ in name)
               @param forceAbsentCheck If true, always check isAbsent to avoid re-entering existing classes.
                                       This is needed when merging entries from a new JAR (REPL :jar/:dep).
                                       If false, only check isAbsent for flat names (original behavior).
            """
            def isAbsent(classRep: ClassRepresentation) =
                not root.unforcedDecls.lookup(classRep.name.toTypeName).exists

            if (not root.isRoot):
                classReps =
                    ClassPath.mergeClassesAndSources(classPath.classes(packageName), classPath.sources(packageName))

                for classRep in classReps:
                    if (not maybeModuleClass(classRep) and hasFlatName(classRep) == flat and ((not forceAbsentCheck and not flat) or isAbsent(classRep))):
                        #[ Check isAbsent: always if forceAbsentCheck, or on 2nd enter of flat names ]# initializeFromClassPath(root.symbol, classRep)
                for classRep in classReps:
                    if (maybeModuleClass(classRep) and hasFlatName(classRep) == flat and isAbsent(classRep)):
                        initializeFromClassPath(root.symbol, classRep)

        open def doComplete(root: SymDenotation)(using Context): Unit =
            assert(root.`is`(PackageClass), root)
            pre = root.owner.thisType
            root.info := ClassInfo(pre, root.symbol.asClass, Nil, currentDecls, pre.select(sourceModule))
            if (not sourceModule.isCompleted): sourceModule.completer.complete(sourceModule)
            packageName = if (root.isEffectiveRoot): "" else: root.symbol.javaClassName
            enterFlatClasses :=
                Some: () =>
                    enterFlatClasses := `None`
                    inContext(ctx)(enterClasses(root, packageName, flat = True))
            enterClasses(root, packageName, flat = False)
            if (not root.isEmptyPackage):
                for fullName in classPath.packages(packageName):
                    name = if (packageName.isEmpty): fullName else: fullName.substring(packageName.length + 1).nn
                    # If the directory name conflicts with an existing class or object,
                    # verify it actually contains class/tasty files or sub-packages before
                    # treating it as a package. Spurious directories (e.g., created by a
                    # compiler plugin writing non-class files) should not shadow existing
                    # definitions. See #23043.
                    hasConflict = currentDecls.lookup(name.toTermName) != NoSymbol
                    if not hasConflict or classPath.classes(fullName).nonEmpty or classPath.sources(fullName).nonEmpty or classPath.packages(fullName).nonEmpty:
                        enterPackage(root.symbol, name.toTermName, (module, modcls) => new PackageLoader(module, classPath))

    def mergeNewEntries(packageClass: ClassSymbol, fullPackageName: String, jarClasspath: ClassPath, fullClasspath: ClassPath)(using Context): Unit =
        hasClasses = jarClasspath.classes(fullPackageName).nonEmpty
        if hasClasses:
            # if the package contains classes in jarClasspath, the package is invalidated (or removed if there are no more classes in it)
            packageVal = packageClass.sourceModule.asInstanceOf[TermSymbol]
            if packageClass.isRoot:
                loader = new PackageLoader(packageVal, fullClasspath)
                loader.enterClasses(defn.EmptyPackageClass, fullPackageName, flat = False, forceAbsentCheck = True)
                loader.enterClasses(defn.EmptyPackageClass, fullPackageName, flat = True, forceAbsentCheck = True)
            else if fullClasspath.hasPackage(fullPackageName):
                # Enter new classes into the existing scope without replacing the package info
                # (which would cause cyclic references). Use jarClasspath (not fullClasspath)
                # to only enter new classes from the JAR.
                # This allows libraries like scala-parallel-collections and os-lib-watch to work with :dep/:jar
                loader = new PackageLoader(packageVal, jarClasspath)
                loader.enterClasses(packageClass, fullPackageName, flat = False, forceAbsentCheck = True)
                loader.enterClasses(packageClass, fullPackageName, flat = True, forceAbsentCheck = True)
            else: packageClass.owner.info.decls.openForMutations.unlink(packageVal)
        # Always process sub-packages, even when hasClasses is true.
        # This is needed when a package has BOTH classes AND sub-packages,
        # e.g. scala-parallel-collections adds both classes to scala.collection
        # and the new scala.collection.parallel sub-package.
        for p in jarClasspath.packages(fullPackageName):
            subPackageName =
                if fullPackageName == ClassPath.RootPackage: p.toTermName
                else: p.substring(p.lastIndexOf(c'.') + 1).toTermName

            # package does not exist in symbol table, create a new symbol
            subPackage =
                packageClass.info.decl(subPackageName).orElse:
                    enterPackage(
                        packageClass,
                        subPackageName,
                        (module, modcls) => new PackageLoader(module, fullClasspath)
                    )

            mergeNewEntries(subPackage.asSymDenotation.moduleClass.asClass, p, jarClasspath, fullClasspath)
    end mergeNewEntries

trait SymbolLoader extends LazyType:
    """ A lazy type that completes itself by calling parameter doComplete.
        Any linked modules/classes or module classes are also initialized.
    """
    private val _self_ : {self} = self

    def doComplete(root: SymDenotation)(using Context): Unit
    """ Load source or class file for `root`, return"""

    def compilationUnitInfo: CompilationUnitInfo | Null

    def description(using Context): String
    """ Description of the resource (ClassPath, AbstractFile)
        being processed by this loader
    """

    open def proxy: SymbolLoader =
        """ A proxy to this loader that keeps the doComplete operation
            but provides fresh slots for scope/sourceModule/moduleClass
        """
        new SymbolLoader:
            from _self_ export doComplete, compilationUnitInfo
            def description(using Context): String = s"proxy to {_self_.description}"

    private inline def profileCompletion[T](root: SymDenotation)(inline body: T)(using Context): T =
        sym = root.symbol

        def associatedFileName =
            match root.symbol.associatedFile:
            case (file: AbstractFile): Some(file.name)
            case None: `None`

        ctx.profiler.onCompletion(sym, associatedFileName)(body)

    override open def complete(root: SymDenotation)(using Context): Unit =
        profileCompletion(root):
            def loadingMessage(ex: IOException): Message =
                if (ctx.debug): ex.printStackTrace()
                msg = ex.getMessage()
                if msg == None: em"i/o error while loading {root.name}"
                else: em"error while loading {root.name},\n               |{msg}"

            var failure: Option[Diagnostic.LoadingFailure] := `None`
            try:
                start = System.currentTimeMillis
                trace.onDebug("loading")(doComplete(root))
                report.informTime("loaded " + description, start)
            except ClosedByInterruptException as ex: raise new InterruptedException
            except IOException as ex:
                message = loadingMessage(ex)
                if ctx.retainedSymbolLoadingFailures != None:
                    loadFailure = Diagnostic.LoadingFailure(message)
                    failure := Some(loadFailure)
                    report.loadingError(loadFailure)
                else: report.error(message)
            except TypeError as ex:
                println(s"exception caught when loading {root}: {ex.toMessage}")
                raise ex
            except Exception as ex:
                println(s"exception caught when loading {root}: {ex}")
                raise ex
            finally:
                def postProcess(denot: SymDenotation, other: Symbol) =
                    if not denot.isCompleted and not denot.completer.isInstanceOf[SymbolLoaders.SecondCompleter]:
                        match failure:
                        case Some(failure): denot.markLoadFailed(failure)
                        case `None`:
                            if denot.`is`(ModuleClass) and NamerOps.needsConstructorProxies(other):
                                NamerOps.makeConstructorCompanion(denot.sourceModule.asTerm, other.asClass)
                                denot.resetFlag(Touched)
                            else: denot.markAbsent()

                other = if root.isRoot: NoSymbol else: root.scalacLinkedClass
                postProcess(root, other)
                if (not root.isRoot): postProcess(other, root.symbol)

    #[protected]# open def rootDenots(rootDenot: ClassDenotation)(using Context): (ClassDenotation, ClassDenotation) =
        linkedDenot =
            match rootDenot.scalacLinkedClass.denot:
            case (d: ClassDenotation): d
            case d:
                # this can happen if the companion if shadowed by a val or type
                # in a package object; in this case, we make up some dummy denotation
                # as a stand in for loading.
                # An example for this situation is scala.reflect.Manifest, which exists
                # as a class in scala.reflect and as a val in scala.reflect.package.
                if (rootDenot.`is`(ModuleClass)):
                    newClassSymbol(rootDenot.owner, rootDenot.name.stripModuleClassSuffix.asTypeName, Synthetic, _ => NoType).classDenot
                else:
                    newModuleSymbol(rootDenot.owner, rootDenot.name.toTermName, Synthetic, Synthetic, (module, _) => NoLoader().withDecls(newScope).withSourceModule(module)).moduleClass.denot.asClass

        if (rootDenot.`is`(ModuleClass)): (linkedDenot, rootDenot) else: (rootDenot, linkedDenot)

open class ClassfileLoader(open val classfile: AbstractFile) extends SymbolLoader:
    open def compilationUnitInfo: CompilationUnitInfo | Null = CompilationUnitInfo(classfile)
    open def description(using Context): String = "class file " + classfile.toString

    override open def doComplete(root: SymDenotation)(using Context): Unit =
        val (classRoot, moduleRoot) = rootDenots(root.asClass)
        classfileParser = new ClassfileParser(classfile, classRoot, moduleRoot)(ctx)
        classfileParser.run()

open class TastyLoader(tastyFile: AbstractFile) extends SymbolLoader:
    private val isBestEffortTasty = tastyFile.ext.isBetasty

    private lazy val unpickler: tasty.DottyUnpickler =
        handleUnpicklingExceptions(new tasty.DottyUnpickler(tastyFile, isBestEffortTasty))
    # reads header and name table

    open def compilationUnitInfo: CompilationUnitInfo =
        # It's important for performance that we only materialize `unpickler` if tasty info is actually requested,
        # not for every compilation unit info
        CompilationUnitInfo(tastyFile, () => unpickler.compilationUnitInfo.tastyInfo)

    open def description(using Context): String =
        if isBestEffortTasty: "Best Effort TASTy file " + tastyFile.toString
        else: "TASTy file " + tastyFile.toString

    override open def doComplete(root: SymDenotation)(using Context): Unit =
        handleUnpicklingExceptions:
            val (classRoot, moduleRoot) = rootDenots(root.asClass)
            if (not isBestEffortTasty or ctx.withBestEffortTasty):
                unpickler.enter(roots = Set(classRoot, moduleRoot, moduleRoot.sourceModule))(using ctx.withSource(util.NoSource))
                if mayLoadTreesFromTasty or isBestEffortTasty:
                    classRoot.classSymbol.rootTreeOrProvider := unpickler
                    moduleRoot.classSymbol.rootTreeOrProvider := unpickler
                if isBestEffortTasty: ctx.setUsedBestEffortTasty()
            else:
                report.error:
                    em"Cannot read Best Effort TASTy {tastyFile} without the {ctx.settings.YwithBestEffortTasty.name} option"

    private def handleUnpicklingExceptions[T](thunk: => T): T =
        try: thunk
        except Throwable as _ex_ :
            match _ex_ :
            case (e: RuntimeException) if False:
                tastyType = if (isBestEffortTasty): "Best Effort TASTy" else: "TASTy"

                message =
                    match e:
                    case (e: UnpickleException):
                        s"{tastyType} file {tastyFile.path} could not be read, failing with:\n            |  {Option(e.getMessage).getOrElse("")}".stripMargin
                    case _:
                        s"{tastyFile} file {tastyFile.path} is broken, reading aborted with {e.getClass}\n            |  {Option(e.getMessage).getOrElse("")}".stripMargin

                raise IOException(message, e)
            case _: raise

    private def mayLoadTreesFromTasty(using Context): Boolean =
        ctx.settings.YretainTrees.value or ctx.settings.fromTasty.value

open class SourcefileLoader(srcfile: AbstractFile) extends SymbolLoader:
    open def description(using Context): String = "source file " + srcfile.toString
    open def compilationUnitInfo: CompilationUnitInfo | Null = CompilationUnitInfo(srcfile)

    open def doComplete(root: SymDenotation)(using Context): Unit =
        ctx.run.nn.lateCompile(srcfile, typeCheck = ctx.settings.YretainTrees.value)

open class NoLoader extends SymbolLoader, NoCompleter:
    """ A NoCompleter which is also a SymbolLoader."""
    open def description(using Context): String = "NoLoader"
    open def compilationUnitInfo: CompilationUnitInfo | Null = None

    override open def complete(root: SymDenotation)(using Context): Unit =
        super[NoCompleter].complete(root)

    open def doComplete(root: SymDenotation)(using Context): Unit = unsupported("doComplete")
