# package dotty.tools.scripting
from java.nio.file import Files, Paths, Path
from java.io import File
from .dotty.tools.dotc import Driver
from .dotty.tools.dotc.core import Contexts
from .Contexts import Context, ctx
from .dotty.tools.io import PlainDirectory, Directory
from .dotty.tools.dotc.classpath import ClassPath
from .Util import *

open class ScriptingDriver(compilerArgs: Array[String], scriptFile: File, scriptArgs: Array[String]) extends Driver:
    open def compileAndRun(pack: (Context ?=> (Path, Seq[Path], String) => Boolean) | Null = None): Option[Throwable] =
        outDir = Files.createTempDirectory("scala3-scripting")
        outDir.toFile.deleteOnExit()
        match setup(compilerArgs :+ scriptFile.getAbsolutePath, initCtx.fresh):
        case Some((toCompile, rootCtx)):
            witness val given_Context: Context =
                rootCtx.fresh.setSetting(rootCtx.settings.outputDir, new PlainDirectory(Directory(outDir)))

            if doCompile(newCompiler, toCompile).hasErrors:
                Some(ScriptingException("Errors encountered during compilation"))
            else:
                try:
                    classpath = s"{ctx.settings.classpath.value}{pathsep}{sys.props("java.class.path")}"

                    val classpathEntries: Seq[Path] =
                        ClassPath.expandPath(classpath, expandStar = True).map(Paths.get(_))

                    match detectMainClassAndMethod(outDir, ctx.settings.javaOutputVersion.value, classpathEntries, scriptFile.toString):
                    case Right((mainClass, mainMethod)):
                        val invokeMain: Boolean = Option(pack).forall(func => func(outDir, classpathEntries, mainClass))
                        if invokeMain: mainMethod.invoke(None, scriptArgs)
                        `None`
                    case Left(ex): Some(ex)
                except java.lang.reflect.InvocationTargetException as e: Some(e.getCause)
                finally: deleteFile(outDir.toFile)
        case `None`: `None`
    end compileAndRun
end ScriptingDriver

case class ScriptingException(msg: String) extends RuntimeException(msg)
