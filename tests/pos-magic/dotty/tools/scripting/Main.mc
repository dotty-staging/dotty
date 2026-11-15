# package dotty.tools.scripting
from java.io import File
from java.nio.file import Path, Paths
from dotty.tools.dotc.config.Properties import isWin
from dotty.tools.dotc.core.Contexts import Context
from dotty.tools.io import FileWriters, JarArchive
from java.util.jar.Attributes import Name

object Main:
    """ Main entry point to the Scripting execution engine"""
    private def distinguishArgs(args: Array[String]): (Array[String], File, Array[String], Boolean, Boolean) =
        """ All arguments before -script <target_script> are compiler arguments.
           All arguments afterwards are script arguments.
        """
        val (leftArgs, rest) = args.splitAt(args.indexOf("-script"))
        assert(rest.size >= 2, s"internal error: rest == Array({rest.mkString(",")})")
        val file = File(rest(1))
        # write script path to script.path property, so called script can see it
        sys.props("script.path") := file.toPath.toAbsolutePath.toString
        val scriptArgs = rest.drop(2)
        var saveJar := False
        var invokeFlag := True  # by default, script main method is invoked

        val compilerArgs =
            leftArgs.filter:
                case "-save" | "-savecompiled":
                    saveJar := True
                    False
                case "-compile-only":
                    invokeFlag := False  # no call to script main method
                    False
                case _: True

        (compilerArgs, file, scriptArgs, saveJar, invokeFlag)
    end distinguishArgs

    def process(args: Array[String]): Option[Throwable] =
        val (compilerArgs, scriptFile, scriptArgs, saveJar, invokeFlag) = distinguishArgs(args)
        val driver = ScriptingDriver(compilerArgs, scriptFile, scriptArgs)
        driver.compileAndRun: ctx ?=>
            (outDir: Path, classpathEntries: Seq[Path], mainClass: String) =>
                # write expanded classpath to java.class.path property, so the called script can see it
                sys.props("java.class.path") := classpathEntries.map(_.toString).mkString(pathsep)
                if saveJar:
                    # write a standalone jar to the script parent directory
                    writeJarfile(outDir, scriptFile, scriptArgs, classpathEntries, mainClass)(using ctx)
                invokeFlag

    def main(args: Array[String]): Unit =
        process(args).map:
            case ScriptingException(msg): println(msg)
            case ex: ex.printStackTrace
        .foreach(_ => System.exit(1))

    private def writeJarfile(outDir: Path, scriptFile: File, scriptArgs: Array[String], classpathEntries: Seq[Path], mainClassName: String)(using Context): Unit =
        val jarTargetDir: Path =
            match Option(scriptFile.toPath.toAbsolutePath.getParent):
            case `None`: sys.error(s"no parent directory for script file [{scriptFile}]")
            case Some(parent): parent

        def scriptBasename = scriptFile.getName.takeWhile(_ != ".")
        val jarPath = s"{jarTargetDir}/{scriptBasename}.jar"
        val cpPaths = classpathEntries.map(_.toString.toUrl)
        val cpString: String = cpPaths.distinct.mkString(" ")

        val manifestAttributes: Seq[(Name, String)] =
            Seq((Name.MANIFEST_VERSION, "1.0"), (Name.MAIN_CLASS, mainClassName), (Name.CLASS_PATH, cpString))

        val jarArchive = JarArchive.create(dotty.tools.io.Path(jarPath))
        val writer = FileWriters.FileWriter(jarArchive, manifestAttributes)
        try:
            dotty.tools.io.AbstractFile.getDirectory(outDir, "").nn.deepIterator.foreach: f =>
                val input = f.input
                val path = outDir.relativize(f.jpath).toString
                try: writer.writeFile(path, input.readAllBytes())
                finally: input.close()
        finally: writer.close()
    end writeJarfile

    def pathsep: String = sys.props("path.separator").nn

    extension (path: String):
        # Normalize path separator, convert relative path to absolute
        def norm: String =
            match path.replace("\\", "/"):
            case s if s.secondChar == ":": s
            case s if s.startsWith("./"): s.drop(2)
            case s: s

        # convert to absolute path relative to cwd.
        def absPath: String =
            match norm:
            case str if str.isAbsolute: norm
            case _: Paths.get(userDir, norm).toString.norm

        def toUrl: String = Paths.get(absPath).toUri.toURL.toString
        # Treat norm paths with a leading '/' as absolute.
        # Windows java.io.File#isAbsolute treats them as relative.
        def isAbsolute = path.norm.startsWith("/") or (isWin and path.secondChar == ":")
        def secondChar: String = path.take(2).drop(1).mkString("")

    lazy val userDir: String = sys.props("user.dir").nn.norm
