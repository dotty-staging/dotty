# package dotty
# package tools
# package scripting
from .utils import scriptsDir
from java.io import File
from java.util import Locale
from java.nio.file import Path, Paths, Files
from .dotty.tools.dotc.config.Properties import *
from scala.sys.process import *
from scala.jdk.CollectionConverters import *

object ScriptTestEnv:
    """Common Code for supporting scripting tests.
       To override the path to the bash executable, set TEST_BASH=<path-to-bash.exe>
       To specify where `dist[*]/target/universal/stage/bin` resides, set TEST_CWD=<working-directory>
       Test scripts run in a bash env, so paths are converted to forward slash via .norm.
    """
    def osname: String = sys.props("os.name").nn.toLowerCase
    def psep: String = sys.props("path.separator").nn
    def userDir: String = sys.props("user.dir").nn.norm
    def testCwd = envOrElse("TEST_CWD", "").norm  # optional working directory TEST_CWD
    def verbose = envOrElse("VERBOSE", "").nonEmpty
    def whichJava: String = whichExe("java")
    def whichBash: String = whichExe("bash")

    def cleanupScalaCLIDirs(): Unit =
        scriptingDir = io.Directory(scriptsDir("/scripting").getPath)
        dottyDir = io.Directory(workingDirectory)

        residueDirs =
            Seq((scriptingDir / ".bsp"), (scriptingDir / ".scala-build"), (dottyDir / ".scala-build"))

        for f in residueDirs: f.deleteRecursively()
        bspDir = dottyDir / ".bsp"
        (bspDir / "scala.json").delete()
        if bspDir.walk.isEmpty: bspDir.delete()

    lazy val nativePackDir: Option[String] =
        def nativeDir(os: String, arch: String) = Some(s"dist/{os}-{arch}/target/universal/stage")

        def nativeOs(os: String) =
            match archNorm:
            case ("aarch64" | "x86_64") as arch: nativeDir(os, arch)
            case _: `None`

        if winshell: nativeDir("win", "x86_64")  # assume x86_64 for now
        else if linux: nativeOs("linux")
        else if mac: nativeOs("mac")
        else: `None`

    def jvmPackDir() =
        println("warning: unknown OS architecture combination, defaulting to JVM launcher.")
        "dist/target/universal/stage"

    def packDir: String = nativePackDir.getOrElse(jvmPackDir())
    def packBinDir: String = s"{packDir}/bin"

    lazy val workingDirectory: String =
        dirstr =
            if testCwd.nonEmpty:
                if verbose: printf("TEST_CWD set to [%s]\n", testCwd)
                testCwd
            else: userDir
        # userDir, if TEST_CWD not set

        # issue warning if things don't look right
        test = Paths.get(s"{dirstr}/{packBinDir}").normalize
        if not test.isDirectory: printf("warning: not found below working directory: %s\n", test.norm)
        if verbose: printf("working directory is [%s]\n", dirstr)
        dirstr

    def envPath: String = envOrElse("PATH", "")

    # remove duplicate entries in path
    def supplementedPath: String =
        s"{packBinDir}{psep}{envJavaHome}/bin{psep}{envScalaHome}/bin{psep}{envPath}".norm

    def adjustedPathEntries: List[String] = supplementedPath.norm.split(psep).toList.distinct
    def adjustedPath: String = adjustedPathEntries.mkString(psep)
    def envPathEntries: List[String] = envPath.split(psep).toList.distinct
    def bashExe: String = envOrElse("TEST_BASH", whichBash)
    def unameExe = which("uname")
    def ostypeFull = if unameExe.nonEmpty: exec(unameExe).mkString else: ""

    def ostype =
        ostypeFull.toLowerCase(Locale.ROOT).takeWhile: cc =>
            cc >= c'a' and cc <= c'z' or cc >= c'A' and cc <= c'Z'

    def archFull = if unameExe.nonEmpty: exec(unameExe, "-m").mkString else: ""

    def archNorm =
        match archFull:
        case "arm64": "aarch64"
        case "amd64": "x86_64"
        case id: id

    def cygwin = ostype == "cygwin"
    def mingw = ostype == "mingw"
    def msys = ostype == "msys"
    def linux = ostype == "linux"
    def mac = ostype == "darwin"
    def winshell: Boolean = cygwin or mingw or msys

    def which(str: String) =
        var out := ""
        # must not use adjusted path here! (causes recursive call / stack overflow)
        envPathEntries.find: entry =>
            it = Paths.get(entry).toAbsolutePath.normalize
            it.toFile.isDirectory and:
                var testpath := s"{it}/{str}".norm
                test = Paths.get(testpath)
                if test.toFile.exists:
                    out := testpath
                    True
                else:
                    test = Paths.get(s"{it}/{str}.exe".norm)
                    if test.toFile.exists:
                        out := testpath
                        True
                    else: False
        out

    def whichExe(basename: String): String =
        exeName = if (osname.toLowerCase.startsWith("windows")): s"{basename}.exe" else: basename
        which(exeName)

    # returned values are:
    # validTest: Boolean   - false if permissions problems occur, true otherwise
    # exitVal:   Int       - the conventional return error code, where zero implies "no errors".
    # stdout: Seq[String]  - the lines captured from STDOUT
    # stderr: Seq[String]  - the lines captured from STDERR
    def bashCommand(cmdstr: String, additionalEnvPairs: List[(String, String)] = Nil): (Boolean, Int, Seq[String], Seq[String]) =
        var (stdout, stderr) := (List.empty[String], List.empty[String])
        if bashExe.toFile.exists:
            def q = "\""
            printf("bashCmd: %s -c %s\n", bashExe, s"{q}{cmdstr}{q}")
            cmd = Seq(bashExe, "-c", cmdstr)
            envPairs = testEnvPairs ++ additionalEnvPairs
            proc = Process(cmd, `None`, *envPairs)
            exitVal = proc ! ProcessLogger((out: String) => stdout ::= out, (err: String) => stderr ::= err)
            # a misconfigured environment (e.g., script is not executable) can prevent script execution
            validTest = not stderr.exists(_.contains("Permission denied"))
            if not validTest:
                System.err.printf("\nunable to execute script, return value is %d\n", exitVal)
                stderr.foreach(System.err.printf("stderr [%s]\n", _))
            (validTest, exitVal, stdout.reverse, stderr.reverse)
        else: (False, -1, Nil, Nil)

    def execCmd(command: String, options: *String): Seq[String] =
        cmd = (command :: options.toList).toSeq
        [line for line in Process(cmd).lazyLines_!]

    # def packLibDir = s"$packDir/lib" // replaced by packMavenDir
    def packMavenDir = s"{packDir}/maven2"
    def packVersionFile = s"{packDir}/VERSION"
    def packBinScalaExists: Boolean = Files.exists(Paths.get(s"{packBinDir}/scala"))

    def packScalaVersion: String =
        versionFile = Paths.get(packVersionFile)
        if Files.exists(versionFile):
            lines = Files.readAllLines(versionFile).asScala
            match lines.find(_.startsWith("version:=")):
            case Some(line): line.drop(9)
            case `None`: sys.error(s"no version:= found in {packVersionFile}")
        else: sys.error(s"no {packVersionFile} found")

    def listJars(dir: String): List[File] =
        packlibDir = Paths.get(dir).toFile
        if packlibDir.isDirectory: packlibDir.listFiles.toList.filter(_.getName.endsWith(".jar")) else: Nil

    # script output expected as "<tag>: <value>"
    def findTaggedLine(tag: String, lines: Seq[String]): String =
        match lines.map(stripColors(_)).find(_.startsWith(tag)):
        case `None`:
            lines.foreach(System.err.printf("line[%s]\n", _))
            sys.error(s"no {tag}: found in script output")
        case Some(cwd): cwd.dropWhile(_ != c' ').trim  # discard tag

    def stripColors(line: String): String =
        # ESC has be seen in the wild replaced by "\u2190"
        # Also, BOM marker appears as ï»¿
        lazy val colorsRegex = "(\u001b|←)\\[[0-9;]*m|ï»¿".r
        colorsRegex.replaceAllIn(line, "")

    def exec(cmd: *String): Seq[String] = Process(cmd).lazyLines_!.toList

    def script2jar(scriptFile: File) =
        jarName = s"{scriptFile.getName.dropExtension}.jar"
        File(scriptFile.getParent, jarName)

    def showScriptUnderTest(scriptFile: File): Unit =
        printf("===> test script name [%s]\n", scriptFile.getName)

    def callExecutableJar(script: File, jar: File, scriptArgs: Array[String] = Array.empty[String]) =
        from scala.sys.process import *
        cmd = Array("java", s"-Dscript.path={script.getName}", "-jar", jar.absPath) ++ scriptArgs
        Process(cmd).lazyLines_!.foreach(println)

    #//////////////////////////////////////////////////////////////////////////////

    def createArgsFile(): String =
        utfCharset = java.nio.charset.StandardCharsets.UTF_8.name
        path = Files.createTempFile("scriptingTest", ".args")
        text = s"-classpath {workingDirectory.absPath}"
        Files.write(path, text.getBytes(utfCharset))
        path.toFile.getAbsolutePath.norm

    def fixHome(s: String): String =
        match s.startsWith("~"):
        case False: s
        case True: s.replaceFirst("~", userHome)

    extension (s: String):
        def norm: String = s.replace(c'\\', c'/')  # bash expects forward slash
        def noDrive = if s.secondChar == ":": s.drop(2).norm else: s.norm
        def toPath: Path = Paths.get(fixHome(s))  # .toAbsolutePath
        def toFile: File = File(s)
        def absPath: String = s.toFile.absPath
        def relpath: String = s.norm.replaceFirst(s"{cwd.norm}/", "")
        def isFile: Boolean = s.toFile.isFile
        def isDirectory: Boolean = s.toFile.isDirectory
        def exists: Boolean = s.toFile.exists
        def name: String = s.toFile.getName
        def getName: String = s.toFile.getName
        def dropExtension: String = s.reverse.dropWhile(_ != c'.').drop(1).reverse
        def parent(up: Int): String = s.norm.split("/").reverse.drop(up).reverse.mkString("/")
        def secondChar: String = s.take(2).drop(1).mkString("")

    extension (p: Path):
        def norm: String = p.normalize.toString.replace(c'\\', c'/')

        def noDrive =
            match p.norm:
            case str if str.drop(1).take(1) == ":": str.drop(2)
            case str: str

        def name: String = p.toFile.getName
        def relpath: Path = cwd.relativize(p).normalize
        def files: Seq[File] = p.toFile.files
        def parent: String = norm.replaceAll("/[^/]*$", "")
        # convert to absolute path relative to cwd.
        def absPath: String = if (p.isAbsolute): p.norm else: Paths.get(userDir, p.norm).norm
        def isDir: Boolean = Files.isDirectory(p)
        def isDirectory: Boolean = p.toFile.isDirectory
        def isFile: Boolean = p.toFile.isFile
        def toUrl: String = Paths.get(absPath).toUri.toURL.toString
        # Used to be an extension on String
        # Treat norm paths with a leading '/' as absolute (Windows java.io.File#isAbsolute treats them as relative)
        #@annotation.nowarn // hidden by Path#isAbsolute
        #def isAbsolute = p.norm.startsWith("/") || (isWin && p.norm.secondChar == ":")

    extension (f: File):
        def name: String = f.getName
        def norm: String = f.toPath.normalize.norm
        def absPath: String = f.getAbsolutePath.norm
        def relpath: Path = f.toPath.relpath
        def files: Seq[File] = f.listFiles.toList
        def parentDir: Path = f.toPath.getParent

    lazy val cwd: Path = Paths.get(".").toAbsolutePath.normalize
    lazy val (scalacPath: String, scalaPath: String) =
        scalac = s"{workingDirectory}/{packBinDir}/scalac".toPath.normalize
        scala = s"{workingDirectory}/{packBinDir}/scala".toPath.normalize
        (scalac.norm, scala.norm)

    # use optional TEST_BASH if defined, otherwise, bash must be in PATH

    # envScalaHome is:
    #    dist[*]/target/universal/stage, if present
    #    else, SCALA_HOME if defined
    #    else, not defined
    lazy val envScalaHome: String =
        printf("scalacPath: %s\n", scalacPath.norm)
        if scalacPath.isFile: scalacPath.replaceAll("/bin/scalac", "")
        else: envOrElse("SCALA_HOME", "not-found").norm

    lazy val javaParent: String = whichJava.parent(2)
    lazy val envJavaHome: String = envOrElse("JAVA_HOME", javaParent)
    lazy val cyghome = envOrElse("CYGWIN", "")
    lazy val msyshome = envOrElse("MSYS", "")

    # remove xtrace, if present, add :igncr: if not present
    lazy val shellopts: String =
        local:
            val value: String = envOrElse("SHELLOPTS", "braceexpand:hashall:igncr:ignoreeof:monitor:vi")
            val list: List[String] = value.split(":").toList

            minlist =
                list.filter:
                    case "igncr" | "xtrace": False
                    case _: True

            if isWin: "igncr" :: minlist else: minlist
        .mkString(":")

    lazy val testEnvPairs =
        pairs =
            List(("JAVA_HOME", envJavaHome), ("SCALA_HOME", envScalaHome), ("PATH", adjustedPath), ("CYGWIN", cyghome), ("MSYS", msyshome), ("SHELLOPTS", shellopts)).filter:
                case (name, valu): valu.nonEmpty

        if verbose: for (k, v) in pairs: printf("%s : %s\n", k, v)
        pairs

    # if unable to execute bash commands, this prevents invalid tests from failing
    lazy val passInvalidTests = envOrElse("PASS_INVALID_TESTS", "").nonEmpty

    def verifyValid(validTest: Boolean): Boolean =
        # !validTest implies unable to execute scripts via bash (e.g., permissions, or bash not found, etc.)
        if not validTest and not passInvalidTests:
            assert(validTest == True, s"unable to call script via bash -c")
        validTest
