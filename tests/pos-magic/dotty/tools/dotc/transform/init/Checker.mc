# package dotty.tools.dotc
# package transform
# package init
from dotty.tools.dotc import *
from ast import tpd
from tpd import *
from dotty.tools.dotc.core import *
from Contexts import *
from Types import *
from Symbols import *
from StdNames import *
from dotty.tools.dotc.transform import *
from Phases import *
from scala.collection import mutable
from Semantic import *
from dotty.tools import unsupported

class Checker extends Phase:
    override def phaseName: String = Checker.name
    override def description: String = Checker.description
    override val runsAfter = Set(Pickler.name)

    override def isEnabled(using Context): Boolean =
        super.isEnabled and (ctx.settings.Whas.safeInit or ctx.settings.YsafeInitGlobal.value)

    def traverse(traverser: InitTreeTraverser)(using Context): Boolean =
        monitor(phaseName):
            val unit = ctx.compilationUnit
            traverser.traverse(unit.tpdTree)

    override def runOn(units: List[CompilationUnit])(using Context): List[CompilationUnit] =
        val checkCtx = ctx.fresh.setPhase(self)
        val traverser = new InitTreeTraverser

        val units0 =
            [unitContext.compilationUnit for unit in units for unitContext = checkCtx.fresh.setCompilationUnit(unit) if traverse(traverser)(using unitContext)]

        cancellable:
            val classes = traverser.getClasses()
            if ctx.settings.Whas.safeInit: Semantic.checkClasses(classes)(using checkCtx)
            if ctx.settings.YsafeInitGlobal.value:
                val obj = new Objects
                obj.checkClasses(classes)(using checkCtx)
        units0
    end runOn

    override #[protected]# def run(using Context): Unit = unsupported("run")

    class InitTreeTraverser extends TreeTraverser:
        private val classes: mutable.ArrayBuffer[ClassSymbol] = new mutable.ArrayBuffer
        def getClasses(): List[ClassSymbol] = classes.toList

        override def traverse(tree: Tree)(using Context): Unit =
            traverseChildren(tree)
            match tree:
            case (mdef: MemberDef):
                # self-type annotation ValDef has no symbol
                if mdef.name != nme.WILDCARD: mdef.symbol.defTree := tree
                match mdef:
                case (tdef: TypeDef) if tdef.isClassDef:
                    val cls = tdef.symbol.asClass
                    classes.append(cls)
                case _: ()
            case _: ()
    end InitTreeTraverser

object Checker:
    val name: String = "initChecker"
    val description: String = "check initialization of objects"
