# package dotty.tools.dotc
# package transform
from .core import *
from .reporting import *
from .reporting.messages import DoubleDefinition
from .DenotTransformers import SymTransformer
from .Contexts import *
from .SymDenotations import SymDenotation
from .Types import *
from .Symbols import *
from .MegaPhase import *
from .Flags import *
from .NameOps import *
from scala.collection import mutable

open class Getters extends MiniPhase, SymTransformer:
    """ Performs the following rewritings for fields of a class:

          <mods> val x: T = e
            -->  <mods> <stable> <accessor> def x: T = e
          <mods> var x: T = e
            -->  <mods> <accessor> def x: T = e

          <mods> val x: T
            -->  <mods> <stable> <accessor> def x: T

          <mods> lazy val x: T = e
            -->  <mods> <accessor> lazy def x: T =e

          <mods> var x: T
            -->  <mods> <accessor> def x: T

          <mods> non-static <module> val x$ = e
            -->  <mods> <module> <accessor> def x$ = e

        Also, generate setters for fields that are private but not private[this]
        The form of a setter is

           <mods> def x_=(init: T): Unit = ()

        Omitted from the rewritings are

         - private[this] fields in classes (excluding traits, value classes)
         - fields generated for static modules (TODO: needed?)
         - parameters, static fields, and fields coming from Java

        The rhs is computed later, in phase Memoize.

        Furthermore, assignments to mutable vars with setters are replaced by setter calls

           p.x = e
            -->  p.x_=(e)

        No fields are generated yet. This is done later in phase Memoize.

        Also, drop the Local flag from all private[this] and protected[this] members.
        This allows subsequent code motions in Flatten.
    """
    private val thisPhase: {self} = self
    from .ast.tpd import *
    override open def phaseName: String = Getters.name
    override open def description: String = Getters.description

    override open def transformSym(d: SymDenotation)(using Context): SymDenotation =
        def noGetterNeeded =
            d.isOneOf(NoGetterNeededFlags) or d.isAllOf(PrivateLocal) and not d.owner.`is`(Trait) and not d.owner.isDerivedValueClass and not d.`is`(Lazy) or d.`is`(Module) and d.isStatic or d.hasAnnotation(defn.ScalaStaticAnnot)
            or d.isSelfSym

        var d1 :=
            if (d.isTerm and (d.`is`(Lazy) or d.owner.isClass) and d.info.isValueType and not noGetterNeeded):
                maybeStable = if (d.isStableMember): StableRealizable else: EmptyFlags
                d.copySymDenotation(
                    initFlags = d.flags | maybeStable | AccessorCreationFlags,
                    info = ExprType(d.info)
                )
                # Note: This change will only affect the SymDenotation itself, not
                # SingleDenotations referring to a getter. In this case it does not
                # seem to be a problem since references to a getter don't care whether
                # it's a `T` or a `=> T`
            else: d

        # Drop the Local flag from all private[this] and protected[this] members.
        if (d1.`is`(Local)):
            if (d1 `ne` d): d1.resetFlag(Local) else: d1 := d1.copySymDenotation(initFlags = d1.flags &~ Local)
        d1

    private val NoGetterNeededFlags = Method | Param | JavaDefined | JavaStatic | PhantomSymbol | Erased
    open val newSetters = mutable.Set.empty[Symbol]

    open def ensureSetter(sym: TermSymbol)(using Context): Symbol =
        setter = sym.setter
        if setter.exists or newSetters.contains(setter): setter
        else:
            newSetter =
                sym.copy(name = sym.name.setterName, info = MethodType(sym.info.widenExpr :: Nil, defn.UnitType)).enteredAfter:
                    thisPhase

            newSetters += newSetter
            if sym.`is`(Private):
                sym.owner.info.decls.toList.find(other => other != newSetter and other.name == newSetter.name and other.info =:= newSetter.info).foreach: other =>
                    report.error(DoubleDefinition(newSetter, other, sym.owner), sym.srcPos)
            newSetter

    override open def transformValDef(tree: ValDef)(using Context): Tree =
        sym = tree.symbol
        if not sym.`is`(Method): return tree
        getterDef = DefDef(sym.asTerm, tree.rhs).withSpan(tree.span).withAttachmentsFrom(tree)
        if not sym.`is`(Mutable): return getterDef
        setter = ensureSetter(sym.asTerm)
        if not newSetters.contains(setter): return getterDef
        setterDef = DefDef(setter.asTerm, unitLiteral)
        Thicket(getterDef, setterDef)

    override open def transformAssign(tree: Assign)(using Context): Tree =
        lsym = tree.lhs.symbol.asTerm
        if lsym.`is`(Method):
            setter = ensureSetter(lsym)
            if setter.exists: #[ possibly setter is not tree.lhs.symbol.setter ]# tree.lhs.setterAppliedTo(setter, tree.rhs).withSpan(tree.span) else: tree
        else: tree

object Getters:
    val name: String = "getters"
    val description: String = "replace non-private vals and vars with getter defs"
