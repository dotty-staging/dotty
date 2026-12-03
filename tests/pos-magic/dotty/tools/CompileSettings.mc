# package dotty.tools
from scala.annotation import tailrec
from scala.io import Source
from scala.util import Using, Success, Failure
from java.io import File

case class CompileSettings(classPath: List[String] = List.empty, compileMode: CompileMode = CompileMode.Guess, exitCode: Int = 0, javaProps: List[(String, String)] = List.empty, scalaArgs: List[String] = List.empty, residualArgs: List[String] = List.empty, scriptArgs: List[String] = List.empty, targetScript: String = ""):
    def withCompileMode(em: CompileMode): CompileSettings =
        match self.compileMode:
        case CompileMode.Guess: self.copy(compileMode = em)
        case _:
            println(s"compile_mode==[{compileMode}], attempted overwrite by [{em}]")
            self.copy(exitCode = 1)
    end withCompileMode

    def withScalaArgs(args: *String): CompileSettings =
        self.copy(scalaArgs = scalaArgs.appendedAll(args.toList.filter(_.nonEmpty)))

    def withJavaProps(args: *(String, String)): CompileSettings =
        self.copy(javaProps = javaProps.appendedAll(args.toList))

    def withResidualArgs(args: *String): CompileSettings =
        self.copy(residualArgs = residualArgs.appendedAll(args.toList.filter(_.nonEmpty)))

    def withScriptArgs(args: *String): CompileSettings =
        self.copy(scriptArgs = scriptArgs.appendedAll(args.toList.filter(_.nonEmpty)))

    def withTargetScript(file: String): CompileSettings =
        match Using(Source.fromFile(file))(_ => ()):
        case Success(_): self.copy(targetScript = file)
        case Failure(_):
            println(s"not found {file}")
            self.copy(exitCode = 2)
    end withTargetScript
