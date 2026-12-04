# package dotty.tools
# package dotc
# package fromtasty
from .core import *
from .Decorators import *
from .Contexts import *
from .Symbols import Symbol, ClassSymbol
from .SymDenotations import ClassDenotation
from .Denotations import staticRef
from .NameOps import *
from .ast.Trees import Tree
from .Phases import Phase
from .core.tasty import Attributes

open class ReadTasty extends Phase:
    """ Load trees from TASTY files"""
    open def phaseName: String = "readTasty"
    override open def isRunnable(using Context): Boolean = ctx.settings.fromTasty.value

    override open def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        withMode(Mode.ReadPositions):
            nextUnits = collection.mutable.ListBuffer.empty[CompilationUnit]
            unitContexts = units.view.map(ctx.fresh.setCompilationUnit)
            for unitContext in unitContexts:
                if addTasty(nextUnits += _)(using unitContext): ()
            nextUnits.toList

    open def addTasty(fn: CompilationUnit => Unit)(using Context): Boolean =
        monitor(phaseName)(readTASTY(ctx.compilationUnit).foreach(fn))

    open def readTASTY(unit: CompilationUnit)(using Context): Option[CompilationUnit] =
        match unit:
        case (unit: TASTYCompilationUnit):
            className = unit.className.toTypeName

            def cannotUnpickle(reason: String): {`None`} =
                report.error(em"class {className} cannot be unpickled because {reason}")
                `None`

            def compilationUnit(cls: Symbol): Option[CompilationUnit] =
                match cls:
                case (cls: ClassSymbol):
                    match (cls.rootTreeOrProvider: @unchecked):
                    case (unpickler: tasty.DottyUnpickler):
                        if (cls.rootTree.isEmpty): `None`
                        else:
                            attributes = unpickler.tastyAttributes
                            if attributes.isJava and not ctx.settings.XjavaTasty.value:
                                # filter out Java compilation units if -Xjava-tasty is not set
                                `None`
                            else if attributes.isOutline and not ctx.settings.XallowOutlineFromTasty.value:
                                cannotUnpickle("it contains outline signatures and -Xallow-outline-from-tasty is not set.")
                            else:
                                unit = CompilationUnit(cls, cls.rootTree, forceTrees = True)
                                unit.pickled += (cls, (() => unpickler.unpickler.bytes))
                                Some(unit)
                    case (tree: Tree[_]):
                        # TODO handle correctly this case correctly to get the tree or avoid it completely.
                        match cls.denot.infoOrCompleter:
                        case _: Some(AlreadyLoadedCompilationUnit(cls.denot.fullName.toString))
                    case _: cannotUnpickle(s"its class file does not have a TASTY attribute")
                case _: `None`

            # The TASTY section in a/b/C.class may either contain a class a.b.C, an object a.b.C, or both.
            # We first try to load the class and fallback to loading the object if the class doesn't exist.
            # Note that if both the class and the object are present, then loading the class will also load
            # the object, this is why we use orElse here, otherwise we could load the object twice and
            # create ambiguities!
            match staticRef(className):
            case (clsd: ClassDenotation):
                match clsd.infoOrCompleter:
                case (info: TastyLoader): info.doComplete(clsd)  # sets cls.rootTreeOrProvider and cls.moduleClass.treeProvider as a side-effect
                case _: ()
                def moduleClass = clsd.owner.info.member(className.moduleClassName).symbol
                compilationUnit(clsd.classSymbol).orElse(compilationUnit(moduleClass))
            case _:
                match staticRef(className.moduleClassName):
                case (clsd: ClassDenotation): compilationUnit(clsd.classSymbol)
                case denot: cannotUnpickle(s"no class file was found for denot: {denot}")
        case unit: Some(unit)

    #[protected]# open def run(using Context): Unit = unsupported("run")
