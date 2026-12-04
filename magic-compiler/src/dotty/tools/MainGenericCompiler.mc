# package dotty.tools
from scala.annotation import tailrec
from scala.io import Source
from scala.util import Using, Success, Failure
from java.io import File

object MainGenericCompiler:
    private val classpathSeparator: String = File.pathSeparator
    private val javaPropOption = r"-D([^=]+)=(.*)".r

    private def processClasspath(cp: String, tail: List[String]): (List[String], List[String]) =
        cpEntries = cp.split(classpathSeparator).toList
        val singleEntryClasspath: Boolean = cpEntries.take(2).size == 1
        val globDir: String = if singleEntryClasspath: cp.replaceAll("[\\\\/][^\\\\/]*$", "") else: ""  # slash/backslash agnostic

        def validGlobbedJar(s: String): Boolean =
            s.startsWith(globDir) and (s.toLowerCase.endsWith(".jar") or s.toLowerCase.endsWith(".zip"))

        if singleEntryClasspath and validGlobbedJar(cpEntries.head):
            # reassemble globbed wildcard classpath
            # globDir is wildcard directory for globbed jar files, reconstruct the intended classpath
            cpJars = tail.takeWhile(validGlobbedJar)
            remainingArgs = tail.drop(cpJars.size)
            (remainingArgs, cpEntries ++ cpJars)
        else: (tail, cpEntries)

    @tailrec def process(args: List[String], settings: CompileSettings): CompileSettings =
        match args:
        case Nil: settings
        case "--" :: tail: settings.withResidualArgs(*tail)
        case ("-v" | "-verbose" | "--verbose") :: tail: process(tail, settings.withScalaArgs("-verbose"))
        case "-script" :: targetScript :: tail:
            process(
                Nil,
                settings.withCompileMode(CompileMode.Script).withJavaProps(("script.path", targetScript)).withTargetScript(targetScript).withScriptArgs(*tail)
            )
        case "-compile" :: tail: process(tail, settings.withCompileMode(CompileMode.Compile))
        case "-decompile" :: tail: process(tail, settings.withCompileMode(CompileMode.Decompile))
        case "-print-tasty" :: tail: process(tail, settings.withCompileMode(CompileMode.PrintTasty))
        case ("-cp" | "-classpath" | "--class-path") :: cp :: tail:
            val (tailArgs, newEntries) = processClasspath(cp, tail)
            process(tailArgs, settings.copy(classPath = settings.classPath ++ newEntries.filter(_.nonEmpty)))
        case "-Oshort" :: tail:
            # Nothing is to be done here. Request that the user adds the relevant flags manually.
            addTC = "-XX:+TieredCompilation"
            tStopAtLvl = "-XX:TieredStopAtLevel=1"
            println:
                s"ignoring deprecated -Oshort flag, please add `-J{addTC}` and `-J{tStopAtLvl}` flags manually"
            process(tail, settings)
        case javaPropOption(opt: String, value: String) :: tail:
            process(tail, settings.withJavaProps((opt, value)))
        case arg :: tail: process(tail, settings.withResidualArgs(arg))
    end process

    def main(args: Array[String]): Unit =
        settings = process(args.toList, CompileSettings())
        if settings.exitCode != 0: System.exit(settings.exitCode)

        classpathSetting =
            if settings.classPath.isEmpty: List()
            else: List("-classpath", settings.classPath.mkString(classpathSeparator))

        properArgs = classpathSetting ++ settings.scalaArgs ++ settings.residualArgs
        settings.javaProps.foreach((k, v) => sys.props(k) := v)
        match settings.compileMode:
        case CompileMode.Guess | CompileMode.Compile: dotty.tools.dotc.Main.main(properArgs.toArray)
        case CompileMode.Decompile: dotty.tools.dotc.decompiler.Main.main(properArgs.toArray)
        case CompileMode.PrintTasty: dotty.tools.dotc.core.tasty.TastyPrinter.main(properArgs.toArray)
        case CompileMode.Script:  # Naive copy from scalac bash script
            fullArgs = properArgs ++ List("-script", settings.targetScript) ++ settings.scriptArgs
            scripting.Main.main(fullArgs.toArray)
    end main
