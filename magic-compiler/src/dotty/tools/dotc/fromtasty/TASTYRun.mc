# package dotty.tools
# package dotc
# package fromtasty
from .io import JarArchive, AbstractFile, Path, FileExtension
from .core.Contexts import *
from .core.Decorators import em
from java.io import File

open class TASTYRun(comp: Compiler, ictx: Context) extends Run(comp, ictx):
    override open def compile(files: List[AbstractFile]): Unit =
        units = tastyUnits(files)
        compileUnits(units)

    private def tastyUnits(files: List[AbstractFile]): List[TASTYCompilationUnit] =
        fromTastyIgnoreList = ctx.settings.YfromTastyIgnoreList.value.toSet

        # Resolve class names of tasty and jar files
        classNames =
            files.flatMap: file =>
                match file.ext:
                case FileExtension.Jar:  # change paths from absolute to relative
                    JarArchive.open(Path(file.path)).deepIterator.filter(_.ext.isTasty).map(_.path.stripPrefix("/")).filter(p => not fromTastyIgnoreList(p.replace("/", File.separator))).map(e => e.stripSuffix(".tasty").replace("/", ".")).toList
                case FileExtension.Tasty: TastyFileUtil.getClassName(file)
                case FileExtension.Betasty if ctx.withBestEffortTasty:
                    TastyFileUtil.getClassName(file, withBestEffortTasty = True)
                case _:
                    report.error(em"File extension given to TASTY compiler is not `tasty` or `jar`: {file.path}")
                    Nil

        classNames.map(new TASTYCompilationUnit(_))
