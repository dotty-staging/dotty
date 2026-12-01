# package dotty.tools.dotc
# package transform
# package init
from .dotty.tools.dotc import *
from .ast import tpd
from .tpd import *
from .dotty.tools.dotc.core import *
from .Contexts import *
from .Types import *
from .Symbols import *
from .StdNames import *
from .dotty.tools.dotc.transform import *
from .Phases import *
from scala.collection import mutable
from .Semantic import *
from .dotty.tools import unsupported

open class Checker extends Phase:
    override open def phaseName: String = Checker.name
    override open def description: String = Checker.description
    override open val runsAfter = Set(Pickler.name)

    override open def isEnabled(using Context): Boolean =
        super.isEnabled and (ctx.settings.Whas.safeInit or ctx.settings.YsafeInitGlobal.value)

    open def traverse(traverser: InitTreeTraverser)(using Context): Boolean =
        monitor(phaseName):
            unit = ctx.compilationUnit
            traverser.traverse(unit.tpdTree)

    override open def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        checkCtx = ctx.fresh.setPhase(self)
        traverser = new InitTreeTraverser

        units0 =
            [unitContext.compilationUnit for unit in units for unitContext = checkCtx.fresh.setCompilationUnit(unit) if traverse(traverser)(using unitContext)]

        cancellable:
            classes = traverser.getClasses()
            if ctx.settings.Whas.safeInit: Semantic.checkClasses(classes)(using checkCtx)
            if ctx.settings.YsafeInitGlobal.value:
                obj = new Objects
                obj.checkClasses(classes)(using checkCtx)
        units0
    end runOn

    override #[protected]# open def run(using Context): Unit = unsupported("run")

    open class InitTreeTraverser extends TreeTraverser:
        private val classes: mutable.ArrayBuffer[ClassSymbol] = new mutable.ArrayBuffer
        open def getClasses(): List[ClassSymbol] = classes.toList

        override open def traverse(tree: Tree)(using Context): Unit =
            traverseChildren(tree)
            match tree:
            case (mdef: MemberDef):
                # self-type annotation ValDef has no symbol
                if mdef.name != nme.WILDCARD: mdef.symbol.defTree := tree
                match mdef:
                case (tdef: TypeDef) if tdef.isClassDef:
                    cls = tdef.symbol.asClass
                    classes.append(cls)
                case _: ()
            case _: ()
    end InitTreeTraverser

object Checker:
    val name: String = "initChecker"
    val description: String = "check initialization of objects"
