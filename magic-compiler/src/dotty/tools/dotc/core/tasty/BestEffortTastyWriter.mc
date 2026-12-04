# package dotty.tools.dotc
# package core
# package tasty
from java.nio.file import Path as JPath, Files as JFiles
from java.nio.channels import ClosedByInterruptException
from java.io import DataOutputStream
from .dotty.tools.io import File, PlainFile
from .dotty.tools.dotc.core.Contexts import Context

object BestEffortTastyWriter:
    def write(dir: JPath, units: List[CompilationUnit])(using Context): Unit =
        if JFiles.exists(dir): JFiles.createDirectories(dir)
        units.foreach: unit =>
            unit.pickled.foreach: (clz, binary) =>
                parts = clz.fullName.mangledString.split(c'.')
                outPath = outputPath(parts.toList, dir)
                outTastyFile = new File(outPath)
                outstream = new PlainFile(outTastyFile).output
                try: outstream.write(binary())
                except ClosedByInterruptException as ex:
                    outTastyFile.delete()  # don't leave an empty or half-written tastyfile around after an interrupt
                    raise ex
                finally: outstream.close()

    def outputPath(parts: List[String], acc: JPath): JPath =
        match parts:
        case Nil: raise new Exception("Invalid class name")
        case last :: Nil:
            name = last.stripSuffix("$")
            acc.resolve(s"{name}.betasty")
        case pkg :: tail:
            next = acc.resolve(pkg)
            if not JFiles.exists(next): JFiles.createDirectory(next)
            outputPath(tail, next)
