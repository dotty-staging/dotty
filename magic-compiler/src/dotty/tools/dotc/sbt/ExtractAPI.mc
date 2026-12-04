# package dotty.tools.dotc
# package sbt
from .ExtractDependencies import internalError
from .ast import Positioned, Trees, tpd
from .core import *
from .core.TypeErrors import TypeError
from .core.Decorators import *
from .Annotations import *
from .Contexts import *
from .Flags import *
from .Phases import *
from .Trees import *
from .Types import *
from .Symbols import *
from .Names import *
from .StdNames import str
from .NameOps import *
from .inlines import Inlines
from .transform import ValueClasses
from .transform import Pickler
from .dotty.tools.io import File, FileExtension
from .util import Property, SourceFile
from java.io import PrintWriter
from .ExtractAPI import NonLocalClassSymbolsInCurrentUnits
from scala.collection import mutable
from scala.util.hashing import MurmurHash3
from .dotty.tools.dotc.util.chaining import *

open class ExtractAPI extends Phase:
    """ This phase sends a representation of the API of classes to sbt via callbacks.

        This is used by sbt for incremental recompilation.

        See the documentation of `ExtractAPICollector`, `ExtractDependencies`,
        `ExtractDependenciesCollector` and
        http://www.scala-sbt.org/1.x/docs/Understanding-Recompilation.html for more
        information on incremental recompilation.

        The following flags affect this phase:
         -Yforce-sbt-phases
         -Ydump-sbt-inc

        @see ExtractDependencies
    """
    override open def phaseName: String = ExtractAPI.name
    override open def description: String = ExtractAPI.description

    override open def isRunnable(using Context): Boolean =
        super.isRunnable and (ctx.runZincPhases or ctx.settings.XjavaTasty.value)

    # Check no needed. Does not transform trees
    override open def isCheckable: Boolean = False
    # when `-Xjava-tasty` is set we actually want to run this phase on Java sources
    override open def skipIfJava(using Context): Boolean = False
    # SuperAccessors need to be part of the API (see the scripted test
    # `trait-super` for an example where this matters), this is only the case
    # after `PostTyper` (unlike `ExtractDependencies`, the simplication to trees
    # done by `PostTyper` do not affect this phase because it only cares about
    # definitions, and `PostTyper` does not change definitions).
    override open def runsAfter: Set[String] = Set(transform.Pickler.name)

    override open def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        doZincCallback = ctx.runZincPhases
        nonLocalClassSymbols = mutable.Set.empty[Symbol]

        units0 =
            if doZincCallback:
                ctx0 = ctx.withProperty(NonLocalClassSymbolsInCurrentUnits, Some(nonLocalClassSymbols))
                super.runOn(units)(using ctx0)
            else: units
        # still run the phase for the side effects (writing TASTy files to -Yearly-tasty-output)

        if doZincCallback: ctx.withIncCallback(recordNonLocalClasses(nonLocalClassSymbols, _))
        if ctx.settings.XjavaTasty.value: units0.filterNot(_.typedAsJava) else: units0  # remove java sources, this is the terminal phase when `-Xjava-tasty` is set
    end runOn

    private def recordNonLocalClasses(nonLocalClassSymbols: mutable.Set[Symbol], cb: interfaces.IncrementalCallback)(using Context): Unit =
        for cls in nonLocalClassSymbols:
            sourceFile = cls.source
            if sourceFile.exists and cls.isDefinedInCurrentRun: recordNonLocalClass(cls, sourceFile, cb)
        ctx.run.nn.asyncTasty.foreach(_.signalAPISent())

    private def recordNonLocalClass(cls: Symbol, sourceFile: SourceFile, cb: interfaces.IncrementalCallback)(using Context): Unit =
        def registerProductNames(fullClassName: String, binaryClassName: String) =
            pathToClassFile = s"{binaryClassName.replace(c'.', java.io.File.separatorChar)}.class"
            outDir = ctx.settings.outputDir.value

            classFile =
                if outDir.ext.isJar:
                    # important detail here, even on Windows, Zinc expects the separator within the jar
                    # to be the system default, (even if in the actual jar file the entry always uses '/').
                    # see https://github.com/sbt/zinc/blob/dcddc1f9cfe542d738582c43f4840e17c053ce81/internal/compiler-bridge/src/main/scala/xsbt/JarUtils.scala#L47
                    new java.io.File(s"{outDir.path}!{pathToClassFile}")
                else: new java.io.File(outDir.file, pathToClassFile)

            cb.generatedNonLocalClass(sourceFile, classFile.toPath(), binaryClassName, fullClassName)
        end registerProductNames

        fullClassName = atPhase(sbtExtractDependenciesPhase)(ExtractDependencies.classNameAsString(cls))
        binaryClassName = cls.binaryClassName
        registerProductNames(fullClassName, binaryClassName)

        # Register the names of top-level module symbols that emit two class files
        isTopLevelUniqueModule =
            cls.owner.`is`(PackageClass) and cls.`is`(ModuleClass) and cls.companionClass == NoSymbol

        if isTopLevelUniqueModule:
            registerProductNames(fullClassName, binaryClassName.stripSuffix(str.MODULE_SUFFIX))
    end recordNonLocalClass

    #[protected]# open def run(using Context): Unit =
        unit = ctx.compilationUnit
        sourceFile = unit.source
        ctx.withIncCallback(cb => cb.startSource(sourceFile))
        nonLocalClassSymbols = ctx.property(NonLocalClassSymbolsInCurrentUnits).get
        apiTraverser = ExtractAPICollector(nonLocalClassSymbols)
        classes = apiTraverser.apiSource(unit.tpdTree)
        mainClasses = apiTraverser.mainClasses
        if (ctx.settings.YdumpSbtInc.value):
            # Append to existing file that should have been created by ExtractDependencies
            sourceFileJPath = sourceFile.jfile
            assert(sourceFileJPath.isPresent, s"unexpected null jpath for {sourceFile}")

            pw =
                new PrintWriter(
                    File(sourceFileJPath.get().toPath).changeExtension(FileExtension.Inc).toFile.bufferedWriter(append = True),
                    True
                )

            try: classes.foreach(source => pw.println(DefaultShowAPI(source)))
            finally: pw.close()
        ctx.withIncCallback: cb =>  # already registered before this unit was suspended
            if not ctx.compilationUnit.suspendedAtInliningPhase:
                classes.foreach(cb.api(sourceFile, _))
                mainClasses.foreach(cb.mainClass(sourceFile, _))

object ExtractAPI:
    val name: String = "sbt-api"
    val description: String = "sends a representation of the API of classes to sbt"
    private val NonLocalClassSymbolsInCurrentUnits: Property.Key[mutable.Set[Symbol]] = Property.Key()
