# package dotty.tools
# package dotc
# package transform
from .ast import Trees, tpd
from .core import *
from .core.Decorators import *
from .MegaPhase import *
from .Types import *
from .Contexts import *
from .Flags import *
from .DenotTransformers import *
from .Phases import *
from .Symbols import *
from .StdNames import *
from .Trees import *
from .TypeErasure import ErasedValueType
from .ValueClasses import *
from .reporting import *
from .reporting.messages import DoubleDefinition
from .NameKinds import SuperAccessorName

object ElimErasedValueType:
    val name: String = "elimErasedValueType"
    val description: String = "expand erased value types to their underlying implementation types"

    def elimEVT(tp: Type)(using Context): Type =
        match tp:
        case ErasedValueType(_, underlying): elimEVT(underlying)
        case (tp: MethodType):
            paramTypes = tp.paramInfos.mapConserve(elimEVT)
            retType = elimEVT(tp.resultType)
            tp.derivedLambdaType(tp.paramNames, paramTypes, retType)
        case _: tp

open class ElimErasedValueType extends MiniPhase, InfoTransformer:
    """ This phase erases ErasedValueType to their underlying type.
        It also removes the synthetic cast methods u2evt$ and evt2u$ which are
        no longer needed afterwards.
        Finally, it checks that we don't introduce "double definitions" of pairs
        of methods that now have the same signature but were not considered matching
        before erasure.
    """
    private val thisPhase: {self} = self
    from .tpd import *
    from .ElimErasedValueType import elimEVT
    override open def phaseName: String = ElimErasedValueType.name
    override open def description: String = ElimErasedValueType.description
    override open def runsAfter: Set[String] = Set(Erasure.name)

    open def transformInfo(tp: Type, sym: Symbol)(using Context): Type =
        match sym:
        case (sym: ClassSymbol) if sym.`is`(ModuleClass):
            match sym.companionClass:
            case (origClass: ClassSymbol) if isDerivedValueClass(origClass):
                cinfo = tp.asInstanceOf[ClassInfo]
                decls1 = cinfo.decls.cloneScope
                # Remove synthetic cast methods introduced by ExtensionMethods,
                # they are no longer needed after this phase.
                decls1.unlink(cinfo.decl(nme.U2EVT).symbol)
                decls1.unlink(cinfo.decl(nme.EVT2U).symbol)
                cinfo.derivedClassInfo(decls = decls1)
            case _: tp
        case _: elimEVT(tp)

    open def transformTypeOfTree(tree: Tree)(using Context): Tree = tree.withType(elimEVT(tree.tpe))

    override open def transformApply(tree: Apply)(using Context): Tree =
        val Apply(fun, args) = tree
        # The casts to and from ErasedValueType are no longer needed once ErasedValueType
        # has been eliminated.
        t = if (fun.symbol.isValueClassConvertMethod): args.head else: tree
        transformTypeOfTree(t)

    private def checkNoClashes(root: Symbol)(using Context) =
        """ Check that we don't have pairs of methods that override each other after
            this phase, yet do not have matching types before erasure.
        """
        opc =
            atPhase(thisPhase):
                new OverridingPairs.Cursor(root):
                    override def isSubParent(parent: Symbol, bc: Symbol)(using Context) =
                        # Need to compute suparents before erasure to not filter out parents
                        # that are bypassed with different types. See neg/11719a.scala.
                        atPhase(elimRepeatedPhase.next)(super.isSubParent(parent, bc))

                    override def exclude(sym: Symbol) = not sym.`is`(Method) or sym.`is`(Bridge) or super.exclude(sym)
                    override def matches(sym1: Symbol, sym2: Symbol) = sym1.signature == sym2.signature

        def checkNoConflict(sym1: Symbol, sym2: Symbol, info: Type)(using Context): Unit =
            site = root.thisType
            info1 = site.memberInfo(sym1)
            info2 = site.memberInfo(sym2)

            # PolyFunction apply methods will be eliminated later during
            # ElimPolyFunction, so we let them pass here.
            def bothPolyApply =
                sym1.name == nme.apply
                and (sym1.owner.derivesFrom(defn.PolyFunctionClass) or sym2.owner.derivesFrom(defn.PolyFunctionClass))

            def oneErasedInline =
                sym1.isInlineMethod and not sym1.isRetainedInlineMethod
                or sym2.isInlineMethod and not sym2.isRetainedInlineMethod

            # super-accessors start as private, and their expanded name can clash after
            # erasure. TODO: Verify that this is OK.
            def bothSuperAccessors = sym1.name.`is`(SuperAccessorName) and sym2.name.`is`(SuperAccessorName)
            if (sym1.name != sym2.name and not bothSuperAccessors or not info1.matchesLoosely(info2) and not bothPolyApply and not oneErasedInline):
                report.error(DoubleDefinition(sym1, sym2, root), root.srcPos)

        while (opc.hasNext):
            sym1 = opc.overriding
            sym2 = opc.overridden
            atPhase(elimByNamePhase.next)(checkNoConflict(sym1, sym2, sym1.info))
            opc.next()

    override open def prepareForTypeDef(tree: TypeDef)(using Context): Context =
        checkNoClashes(tree.symbol)
        ctx

    override open def transformInlined(tree: Inlined)(using Context): Tree = transformTypeOfTree(tree)
    override open def transformIdent(tree: Ident)(using Context): Tree = transformTypeOfTree(tree)
    override open def transformSelect(tree: Select)(using Context): Tree = transformTypeOfTree(tree)
    override open def transformTypeTree(tree: TypeTree)(using Context): Tree = transformTypeOfTree(tree)
