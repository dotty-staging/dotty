# package dotty.tools.dotc
# package transform
from .MegaPhase import *
from .core.DenotTransformers import *
from .core.Symbols import *
from .core.Contexts import *
from .core.Flags import *
from .core.Decorators import *
from .core.StdNames import nme
from .core.Names import *
from .core.NameKinds import TempResultName
from .core.Constants import *
from .util import Store
from .dotty.tools import initialize
from .ast.tpd import *
from scala.annotation import threadUnsafe
from scala.collection import mutable

open class CapturedVars extends MiniPhase, IdentityDenotTransformer:
    """ This phase translates variables that are captured in closures to
        heap-allocated refs.
    """
    private val thisPhase: {self} = self
    override open def phaseName: String = CapturedVars.name
    override open def description: String = CapturedVars.description
    private val captured = mutable.Set.empty[Symbol]

    private class RefInfo(using Context):
        val refClassKeys: collection.Set[Symbol] =
            """ The classes for which a Ref type exists."""
            defn.ScalaNumericValueClasses() `union` Set(defn.BooleanClass, defn.ObjectClass)

        @threadUnsafe lazy val refClass: Map[Symbol, Symbol] =
            refClassKeys.map(rc => (rc, requiredClass(s"scala.runtime.{rc.name}Ref"))).toMap

        @threadUnsafe lazy val volatileRefClass: Map[Symbol, Symbol] =
            refClassKeys.map(rc => (rc, requiredClass(s"scala.runtime.Volatile{rc.name}Ref"))).toMap

    private var myRefInfo: RefInfo | Null := None
    private def refInfo(using Context): RefInfo = initialize(myRefInfo, myRefInfo := _, new RefInfo)

    override open def prepareForUnit(tree: Tree)(using Context): Context =
        captured.clear()
        atPhase(thisPhase)(CapturedVars.collect(captured)).traverse(tree)
        ctx

    open def refClass(cls: Symbol, isVolatile: Boolean)(using Context): Symbol =
        """ The {Volatile|}{Int|Double|...|Object}Ref class corresponding to the class `cls`,
            depending on whether the reference should be @volatile
        """
        refMap = if (isVolatile): refInfo.volatileRefClass else: refInfo.refClass
        if (cls.isClass): refMap.getOrElse(cls, refMap(defn.ObjectClass)) else: refMap(defn.ObjectClass)

    override open def prepareForValDef(vdef: ValDef)(using Context): Context =
        sym = atPhase(thisPhase)(vdef.symbol)
        if captured.contains(sym):
            newd =
                atPhase(thisPhase)(sym.denot).copySymDenotation(
                    info = refClass(sym.info.classSymbol, sym.hasAnnotation(defn.VolatileAnnot)).typeRef,
                    initFlags = sym.flags &~ Mutable
                )

            newd.removeAnnotation(defn.VolatileAnnot)
            newd.installAfter(thisPhase)
        ctx

    override open def transformValDef(vdef: ValDef)(using Context): Tree =
        vble = vdef.symbol
        if (captured.contains(vble)):
            def boxMethod(name: TermName): Tree =
                ref(vble.info.classSymbol.companionModule.info.member(name).symbol)

            cpy.ValDef(vdef)(
                rhs = boxMethod(nme.create).appliedTo(vdef.rhs),
                tpt = TypeTree(vble.info).withSpan(vdef.tpt.span)
            )
        else: vdef

    override open def transformIdent(id: Ident)(using Context): Tree =
        vble = id.symbol
        if (captured.contains(vble)):
            id.select(nme.elem).ensureConforms(atPhase(thisPhase)(vble.denot).info)
        else: id

    override open def transformAssign(tree: Assign)(using Context): Tree =
        """ If assignment is to a boxed ref type, e.g.

                intRef.elem = expr

            the lhs can be followed by a cast as an artifact of nested translation.
            In that case, drop the cast.
        """
        match tree.lhs:
        case TypeApply(Select(Select(_, nme.elem) as qual, nme.asInstanceOf_), _):
            cpy.Assign(tree)(qual, tree.rhs)
        case _: tree

object CapturedVars:
    val name: String = "capturedVars"
    val description: String = "represent vars captured by closures as heap objects"

    def collect(captured: mutable.Set[Symbol]): TreeTraverser =
        new:
            def traverse(tree: Tree)(using Context) =
                match tree:
                case (id: Ident):
                    sym = id.symbol
                    if sym.isMutableVar and sym.owner.isTerm:
                        enclMeth = ctx.owner.enclosingMethod
                        if sym.enclosingMethod != enclMeth:
                            report.log(i"capturing {sym} in {sym.enclosingMethod}, referenced from {enclMeth}")
                            captured += sym
                case _: traverseChildren(tree)
end CapturedVars
