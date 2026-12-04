# package dotty.tools
# package dotc
# package core
from .TypeErrors import TypeError
from java.io import IOException, File
from java.nio.channels import ClosedByInterruptException
from .dotty.tools.dotc.classpath import ClassPath, ClassRepresentation, PackageNameUtils
from .dotty.tools.io import AbstractFile
from .Contexts import *
from .Symbols import *
from .Flags import *
from .SymDenotations import *
from .Types import *
from .Scopes import *
from .Names import *
from .NameOps import *
from .StdNames import *
from .classfile import ClassfileParser
from .Decorators import *
from .util import NoSourcePosition, Stats
from .reporting import Diagnostic, Message, trace
from .ast.Desugar import desugar
from .parsing.JavaParsers import OutlineJavaParser
from .parsing.Parsers import OutlineParser
from .dotty.tools.tasty import UnpickleException
from .dotty.tools.tasty.besteffort import BestEffortTastyHeaderUnpickler

open class TastyLoader(tastyFile: AbstractFile) extends SymbolLoader:
    private val isBestEffortTasty = tastyFile.ext.isBetasty

    private lazy val unpickler: tasty.DottyUnpickler =
        handleUnpicklingExceptions(new tasty.DottyUnpickler(tastyFile, isBestEffortTasty))
    # reads header and name table

    open def compilationUnitInfo: CompilationUnitInfo =
        # It's important for performance that we only materialize `unpickler` if tasty info is actually requested,
        # not for every compilation unit info
        CompilationUnitInfo(tastyFile, () => unpickler.compilationUnitInfo.tastyInfo)

    open def description(using Context): String =
        if isBestEffortTasty: "Best Effort TASTy file " + tastyFile.toString
        else: "TASTy file " + tastyFile.toString

    override open def doComplete(root: SymDenotation)(using Context): Unit =
        handleUnpicklingExceptions:
            val (classRoot, moduleRoot) = rootDenots(root.asClass)
            if (not isBestEffortTasty or ctx.withBestEffortTasty):
                unpickler.enter(roots = Set(classRoot, moduleRoot, moduleRoot.sourceModule))(using ctx.withSource(util.NoSource))
                if mayLoadTreesFromTasty or isBestEffortTasty:
                    classRoot.classSymbol.rootTreeOrProvider := unpickler
                    moduleRoot.classSymbol.rootTreeOrProvider := unpickler
                if isBestEffortTasty: ctx.setUsedBestEffortTasty()
            else:
                report.error:
                    em"Cannot read Best Effort TASTy {tastyFile} without the {ctx.settings.YwithBestEffortTasty.name} option"

    private def handleUnpicklingExceptions[T](thunk: => T): T =
        try: thunk
        except RuntimeException as _ex_ :
            match _ex_ :
            case (e: RuntimeException) if False:
                tastyType = if (isBestEffortTasty): "Best Effort TASTy" else: "TASTy"

                message =
                    match e:
                    case (e: UnpickleException):
                        s"{tastyType} file {tastyFile.path} could not be read, failing with:\n            |  {Option(e.getMessage).getOrElse("")}".stripMargin
                    case _:
                        s"{tastyFile} file {tastyFile.path} is broken, reading aborted with {e.getClass}\n            |  {Option(e.getMessage).getOrElse("")}".stripMargin

                raise IOException(message, e)
            case _: raise

    private def mayLoadTreesFromTasty(using Context): Boolean =
        ctx.settings.YretainTrees.value or ctx.settings.fromTasty.value
