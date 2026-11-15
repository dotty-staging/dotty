# package dotty.tools.backend.jvm
from dotty.tools.backend import ScalaPrimitives
from dotty.tools.backend.jvm.opt import *
from dotty.tools.dotc import CompilationUnit, report
from dotty.tools.dotc.core.Contexts import Context
from dotty.tools.dotc.core.Phases import Phase
from dotty.tools.io import JarArchive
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
            val primitives = ScalaPrimitives()
            val classBTypeCache = new ClassBType.Cache

            val gen =
                if ctx.settings.optInlineEnabled or ctx.settings.optAnyEnabled:
                    val byteCodeRepository = new BCodeRepository(ctx.platform.classPath)
                    val bTypesFromClassfile = new BTypesFromClassfile(byteCodeRepository, classBTypeCache)
                    val bTypeLoader = new BTypeLoader(primitives, classBTypeCache, Some(bTypesFromClassfile))
                    val knownBTypes = new KnownBTypes(bTypeLoader)
                    val optimizerKnownBTypes = new OptimizerKnownBTypes(bTypeLoader)
                    val callGraph = new OptimizerCallGraph(byteCodeRepository, bTypesFromClassfile)
                    val bc = BCode(knownBTypes, bTypeLoader, primitives, callGraph)
                    val optSettings = new OptimizerSettings

                    val closureOptimizer =
                        new ClosureOptimizer(
                            byteCodeRepository,
                            callGraph,
                            optimizerKnownBTypes,
                            bTypesFromClassfile,
                            optSettings
                        )

                    val heuristics =
                        new InlinerHeuristics(byteCodeRepository, callGraph, optimizerKnownBTypes, optSettings)

                    val globalOpt =
                        new GlobalOptimizer(
                            callGraph,
                            classBTypeCache,
                            bTypesFromClassfile,
                            byteCodeRepository,
                            heuristics,
                            closureOptimizer,
                            optSettings
                        )

                    val localOpt =
                        new LocalOptimizer(callGraph, globalOpt, optimizerKnownBTypes, bTypesFromClassfile, optSettings)

                    val globalOptOption =
                        Option.when(ctx.settings.optInlineEnabled or ctx.settings.optClosureInvocations)(globalOpt)

                    val localOptOption = Option.when(ctx.settings.optAnyEnabled)(localOpt)
                    CodeGen(self, bc, localOptOption, globalOptOption)
                else:
                    val bTypeLoader = new BTypeLoader(primitives, classBTypeCache, `None`)
                    val knownBTypes = new KnownBTypes(bTypeLoader)
                    val bc = BCode(knownBTypes, bTypeLoader, primitives, DisabledCallGraph)
                    CodeGen(self, bc, `None`, `None`)

            codeGen := gen
            gen
        case cg: cg

    #[protected]# override def run(using ctx: Context): Unit = getCodeGen().addCompilationUnit()

    override def runOn(units: List[CompilationUnit])(using ctx: Context): List[CompilationUnit] =
        try:
            val result = super.runOn(units)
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
