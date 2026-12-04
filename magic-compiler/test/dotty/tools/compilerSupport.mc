# package dotty.tools
from javax.tools import *
from java.io import *
from java.nio.file import *
from java.net import URI
from scala.jdk.CollectionConverters import *
from .dotty.tools.dotc import *
from .core import *
from .core.Contexts import *
from .dotc.core.Comments import ContextDoc, ContextDocstrings

def inCompilerContext[T](classpath: String, separateRun: Boolean = True, scalaSources: *String)(op: Context ?=> T): T =
    """ Initialize a compiler context with the given `classpath`, compile all
        `scalaSources`, then run `op`.

        If `separateRun` is true , then `op` will be run in a new run different from the
        one used to compile the sources, this makes it easier to test for potential
        issues involving retrieving symbols defined in a previous run.
    """
    compiler = new Compiler
    rootCtx = initCtx(classpath)
    firstRun = compiler.newRun(using rootCtx)
    firstRun.compileFromStrings(scalaSources.toList)
    opRun = if separateRun: compiler.newRun(using rootCtx) else: firstRun
    op(using opRun.runContext)

private def initCtx(classpath: String): Context =
    ctx0 = (new ContextBase).initialCtx.fresh
    ctx0.setSetting(ctx0.settings.classpath, classpath)
    ctx0.setProperty(ContextDoc, new ContextDocstrings)
    ctx0

def withJavaCompiled[T](javaSources: *JavaFileObject)(op: Path => T): T =
    """ Compile `javaSources` with javac, then pass the compilation output directory
        to `op`. This directory will be deleted when op returns.
    """
    javaOutputDir = Files.createTempDirectory("withJavaCompiled")
    try:
        javac = ToolProvider.getSystemJavaCompiler()
        options = List("-d", javaOutputDir.toString)
        javac.getTask(None, None, None, options.asJava, None, javaSources.asJava).call()
        op(javaOutputDir)
    finally: deleteDirectory(javaOutputDir.toFile)

def deleteDirectory(directory: File): Unit =
    """ Recursively delete a directory."""
    directory.listFiles.toList.foreach: file =>
        if (file.isDirectory): deleteDirectory(file)
        file.delete()

class VirtualJavaSource(fileName: String, code: String) extends SimpleJavaFileObject(URI.create("string:///" + fileName), JavaFileObject.Kind.SOURCE):
    override def getCharContent(ignoreEncodingErrors: Boolean): String = code
