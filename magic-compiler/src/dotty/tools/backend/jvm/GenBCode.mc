# package dotty.tools.backend.jvm
from .BTypes import ClassBType
from .dotty.tools.backend import ScalaPrimitives
from .dotty.tools.backend.jvm.opt import *
from .dotty.tools.dotc import CompilationUnit, report
from .dotty.tools.dotc.core.Contexts import Context
from .dotty.tools.dotc.core.Phases import Phase
from .dotty.tools.io import JarArchive
from scala.annotation import stableNull

class GenBCode extends Phase:
    """Code generation has 3 parts:
       1. Translating trees to Java bytecode
       2. Optimizing the bytecode, if the user requested it
       3. Emitting the bytecode to class files.

       Part 1 requires a Context, and must therefore be done sequentially.
       Parts 2 and 3 do not require a Context and can be parallelized.

       It is crucial that parts 2 and 3 do not accidentally depend on a Context,
       which is why we have abstractions to eagerly fetch data from it such as OptimizerSettings.
    """
    override def phaseName: String = GenBCode.name
    override def description: String = GenBCode.description

    override def isRunnable(using ctx: Context): Boolean =
        super.isRunnable and not ctx.usedBestEffortTasty

    @stableNull private var codeGen: CodeGen | Null := None

    private def getCodeGen()(using ctx: Context): CodeGen =
        match codeGen:
        case None:
            primitives = ScalaPrimitives()
            classBTypeCache = new ClassBType.Cache

            gen =
                if ctx.settings.optInlineEnabled or ctx.settings.optAnyEnabled:
                    byteCodeRepository = new BCodeRepository(ctx.platform.classPath)
                    bTypesFromClassfile = new BTypesFromClassfile(byteCodeRepository, classBTypeCache)
                    bTypeLoader = new BTypeLoader(primitives, classBTypeCache, Some(bTypesFromClassfile))
                    knownBTypes = new KnownBTypes(bTypeLoader)
                    optimizerKnownBTypes = new OptimizerKnownBTypes(bTypeLoader)
                    callGraph = new OptimizerCallGraph(byteCodeRepository, bTypesFromClassfile)
                    bc = BCode(knownBTypes, bTypeLoader, primitives, callGraph)
                    optSettings = new OptimizerSettings

                    closureOptimizer =
                        new ClosureOptimizer(
                            byteCodeRepository,
                            callGraph,
                            optimizerKnownBTypes,
                            bTypesFromClassfile,
                            optSettings
                        )

                    heuristics = new InlinerHeuristics(byteCodeRepository, callGraph, optimizerKnownBTypes, optSettings)

                    globalOpt =
                        new GlobalOptimizer(
                            callGraph,
                            classBTypeCache,
                            bTypesFromClassfile,
                            byteCodeRepository,
                            heuristics,
                            closureOptimizer,
                            optSettings
                        )

                    localOpt =
                        new LocalOptimizer(callGraph, globalOpt, optimizerKnownBTypes, bTypesFromClassfile, optSettings)

                    globalOptOption =
                        Option.when(ctx.settings.optInlineEnabled or ctx.settings.optClosureInvocations)(globalOpt)

                    localOptOption = Option.when(ctx.settings.optAnyEnabled)(localOpt)
                    CodeGen(self, bc, localOptOption, globalOptOption)
                else:
                    bTypeLoader = new BTypeLoader(primitives, classBTypeCache, `None`)
                    knownBTypes = new KnownBTypes(bTypeLoader)
                    bc = BCode(knownBTypes, bTypeLoader, primitives, DisabledCallGraph)
                    CodeGen(self, bc, `None`, `None`)

            codeGen := gen
            gen
        case cg: cg

    #[protected]# override def run(using ctx: Context): Unit = getCodeGen().addCompilationUnit()

    override def runOn(units: List[CompilationUnit])(using ctx: Context): List[CompilationUnit] =
        try:
            result = super.runOn(units)
            if codeGen != None: codeGen.finish(result)
            result
        finally:
            match ctx.settings.outputDir.value:
            case (jar: JarArchive):
                if (ctx.run.nn.suspendedUnits.nonEmpty):
                    # If we close the jar the next run will not be able to write on the jar.
                    # But if we do not close it we cannot use it as part of the macro classpath of the suspended files.
                    report.error:
                        "Cannot suspend and output to a jar at the same time. See suspension with -Xprint-suspension."
                jar.close()
            case _: ()
            if codeGen != None: codeGen.close()

object GenBCode:
    val name: String = "genBCode"
    val description: String = "generate JVM bytecode"
