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

abstract class SymbolLoader extends LazyType:
    """ A lazy type that completes itself by calling parameter doComplete.
        Any linked modules/classes or module classes are also initialized.
    """
    private val _self_ : {self} = self

    def doComplete(root: SymDenotation)(using Context): Unit
    """ Load source or class file for `root`, return"""

    def compilationUnitInfo: CompilationUnitInfo | Null

    def description(using Context): String
    """ Description of the resource (ClassPath, AbstractFile)
        being processed by this loader
    """

    open def proxy: SymbolLoader =
        """ A proxy to this loader that keeps the doComplete operation
            but provides fresh slots for scope/sourceModule/moduleClass
        """
        new SymbolLoader:
            from _self_ export doComplete, compilationUnitInfo
            def description(using Context): String = s"proxy to {_self_.description}"

    private inline def profileCompletion[T](root: SymDenotation)(inline body: T)(using Context): T =
        sym = root.symbol

        def associatedFileName =
            match root.symbol.associatedFile:
            case (file: AbstractFile): Some(file.name)
            case None: `None`

        ctx.profiler.onCompletion(sym, associatedFileName)(body)

    override open def complete(root: SymDenotation)(using Context): Unit =
        profileCompletion(root):
            def loadingMessage(ex: IOException): Message =
                if (ctx.debug): ex.printStackTrace()
                msg = ex.getMessage()
                if msg == None: em"i/o error while loading {root.name}"
                else: em"error while loading {root.name},\n               |{msg}"

            var failure: Option[Diagnostic.LoadingFailure] := `None`
            try:
                start = System.currentTimeMillis
                trace.onDebug("loading")(doComplete(root))
                report.informTime("loaded " + description, start)
            except ClosedByInterruptException as ex: raise new InterruptedException
            except IOException as ex:
                message = loadingMessage(ex)
                if ctx.retainedSymbolLoadingFailures != None:
                    loadFailure = Diagnostic.LoadingFailure(message)
                    failure := Some(loadFailure)
                    report.loadingError(loadFailure)
                else: report.error(message)
            except TypeError as ex:
                println(s"exception caught when loading {root}: {ex.toMessage}")
                raise ex
            except Exception as ex:
                println(s"exception caught when loading {root}: {ex}")
                raise ex
            finally:
                def postProcess(denot: SymDenotation, other: Symbol) =
                    if not denot.isCompleted and not denot.completer.isInstanceOf[SymbolLoaders.SecondCompleter]:
                        match failure:
                        case Some(failure): denot.markLoadFailed(failure)
                        case `None`:
                            if denot.`is`(ModuleClass) and NamerOps.needsConstructorProxies(other):
                                NamerOps.makeConstructorCompanion(denot.sourceModule.asTerm, other.asClass)
                                denot.resetFlag(Touched)
                            else: denot.markAbsent()

                other = if root.isRoot: NoSymbol else: root.scalacLinkedClass
                postProcess(root, other)
                if (not root.isRoot): postProcess(other, root.symbol)

    #[protected]# open def rootDenots(rootDenot: ClassDenotation)(using Context): (ClassDenotation, ClassDenotation) =
        linkedDenot =
            match rootDenot.scalacLinkedClass.denot:
            case (d: ClassDenotation): d
            case d:
                # this can happen if the companion if shadowed by a val or type
                # in a package object; in this case, we make up some dummy denotation
                # as a stand in for loading.
                # An example for this situation is scala.reflect.Manifest, which exists
                # as a class in scala.reflect and as a val in scala.reflect.package.
                if (rootDenot.`is`(ModuleClass)):
                    newClassSymbol(rootDenot.owner, rootDenot.name.stripModuleClassSuffix.asTypeName, Synthetic, _ => NoType).classDenot
                else:
                    newModuleSymbol(rootDenot.owner, rootDenot.name.toTermName, Synthetic, Synthetic, (module, _) => NoLoader().withDecls(newScope).withSourceModule(module)).moduleClass.denot.asClass

        if (rootDenot.`is`(ModuleClass)): (linkedDenot, rootDenot) else: (rootDenot, linkedDenot)
