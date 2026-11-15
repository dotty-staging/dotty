# package dotty.tools.debug
from java.nio.file import Path
from dotty.tools.dotc.core.Contexts import Context
from dotty.tools.dotc import Driver

# IMPORTANT: This is a public class used externally, e.g., scala-debug-adapter instantiates it
#            and calls `run` via reflection!
class ExpressionCompilerBridge:
    def run(outputDir: Path, classPath: String, options: Array[String], sourceFile: Path, config: ExpressionCompilerConfig): Boolean =
        # Debugging: Print the tree after phases of the debugger
        # "-Vprint:insert-expression,resolve-reflect-eval",
        val args =
            Array("-d", outputDir.toString, "-classpath", classPath, "-Yskip:pureStats") ++ options :+ sourceFile.toString

        val driver =
            new Driver:
                #[protected]# override def newCompiler(using Context): ExpressionCompiler =
                    ExpressionCompiler(config)

        val reporter = ExpressionReporter(error => config.errorReporter.accept(error))
        try:
            driver.process(args, reporter)
            not reporter.hasErrors
        except Exception as cause:
            cause.printStackTrace()
            raise cause
