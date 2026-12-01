# package dotty.tools.scripting
from java.nio.file import Files, Paths, Path
from .dotty.tools.dotc import Driver
from .dotty.tools.dotc.core import Contexts
from .Contexts import Context, ctx
from .dotty.tools.io import PlainDirectory, Directory
from .dotty.tools.dotc.classpath import ClassPath
from .Util import *
from .dotty.tools.dotc.util import SourceFile

open class StringDriver(compilerArgs: Array[String], scalaSource: String) extends Driver:
    override open def sourcesRequired: Boolean = False

    open def compileAndRun(classpath: List[String] = Nil): Option[Throwable] =
        outDir = Files.createTempDirectory("scala3-expression")
        outDir.toFile.deleteOnExit()
        match setup(compilerArgs, initCtx.fresh):
        case Some((toCompile, rootCtx)):
            witness val given_Context: Context =
                rootCtx.fresh.setSetting(rootCtx.settings.outputDir, new PlainDirectory(Directory(outDir)))

            compiler = newCompiler
            source = SourceFile.virtual("expression", scalaSource)
            compiler.newRun.compileSources(List(source))
            output = ctx.settings.outputDir.value
            if ctx.reporter.hasErrors: Some(StringDriverException("Errors encountered during compilation"))
            else:
                try:
                    classpath = s"{ctx.settings.classpath.value}{pathsep}{sys.props("java.class.path")}"

                    val classpathEntries: Seq[Path] =
                        ClassPath.expandPath(classpath, expandStar = True).map(Paths.get(_))

                    sys.props("java.class.path") := classpathEntries.map(_.toString).mkString(pathsep)
                    match detectMainClassAndMethod(outDir, ctx.settings.javaOutputVersion.value, classpathEntries, scalaSource):
                    case Right((mainClass, mainMethod)):
                        mainMethod.invoke(None, Array.empty[String])
                        `None`
                    case Left(ex): Some(ex)
                except java.lang.reflect.InvocationTargetException as e: Some(e.getCause)
                finally: deleteFile(outDir.toFile)
        case `None`: `None`
    end compileAndRun
end StringDriver

case class StringDriverException(msg: String) extends RuntimeException(msg)
