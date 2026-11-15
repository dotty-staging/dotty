# package dotty.tools.dotc
# package transform
from core import *
from DenotTransformers import *
from Contexts import *
from Phases import *
from SymDenotations import SymDenotation
from Denotations import *
from Symbols import *
from Constants import *
from MegaPhase import *
from NameOps import *
from NameKinds import TraitSetterName
from Flags import *
from Decorators import *
from StdNames import nme
from sjs.JSSymUtils import *
from util import Store
from scala.compiletime import uninitialized
from scala.collection import mutable

object Memoize:
    val name: String = "memoize"
    val description: String = "add private fields to getters and setters"

    private class MyState:
        val classesThatNeedReleaseFence = mutable.Set.empty[Symbol]

class Memoize extends MiniPhase, IdentityDenotTransformer:
    """ Provides the implementations of all getters and setters, introducing
        fields to hold the value accessed by them.
        TODO: Make LazyVals a part of this phase?

          <accessor> <stable> <mods> def x(): T = e
            -->  private val x: T = e
                 <accessor> <stable> <mods> def x(): T = x

          <accessor> <mods> def x(): T = e
            -->  private[this] var x: T = e
                 <accessor> <mods> def x(): T = x

          <accessor> <mods> def x_=(y: T): Unit = ()
            --> <accessor> <mods> def x_=(y: T): Unit = x = y
    """
    private val thisPhase: {self} = self
    from Memoize import MyState
    from ast.tpd import *
    override def phaseName: String = Memoize.name
    override def description: String = Memoize.description
    private var MyState: Store.Location[MyState] := uninitialized
    private def myState(using Context): MyState = ctx.store(MyState)
    override def initContext(ctx: FreshContext): Unit = MyState := ctx.addLocation[MyState]()

    #[ Makes sure that, after getters and constructors gen, there doesn't
     * exist non-deferred definitions that are not implemented. ]#
    override def checkPostCondition(tree: Tree)(using Context): Unit =
        def errorLackImplementation(t: Tree) =
            val definingPhase = phaseOf(t.symbol.initial.validFor.firstPhaseId)
            raise:
                new AssertionError(i"Non-deferred definition introduced by {definingPhase} lacks implementation: {t}")

        match tree:
        case (ddef: DefDef) if not ddef.symbol.`is`(Deferred) and not ddef.symbol.isConstructor and #[ constructors bodies are added later at phase Constructors ]# ddef.rhs == EmptyTree:
            errorLackImplementation(ddef)
        case (tdef: TypeDef) if tdef.symbol.isClass and not tdef.symbol.`is`(Deferred) and tdef.rhs == EmptyTree:
            errorLackImplementation(tdef)
        case _: ()
        super.checkPostCondition(tree)

    override def runsAfter: Set[String] = Set(Mixin.name)
    """ Should run after mixin so that fields get generated in the
        class that contains the concrete getter rather than the trait
        that defines it.
    """

    override def prepareForUnit(tree: Tree)(using Context): Context =
        ctx.fresh.updateStore(MyState, new MyState)

    override def transformTemplate(tree: Template)(using Context): Tree =
        val cls = ctx.owner.asClass
        if myState.classesThatNeedReleaseFence.contains(cls):
            val releaseFenceCall = ref(defn.staticsMethodRef(nme.releaseFence)).appliedToNone
            cpy.Template(tree)(tree.constr, tree.parents, Nil, tree._self_, tree.body :+ releaseFenceCall)
        else: tree

    private def isSetterForOverriddenTraitVal(setter: Symbol)(using Context): Boolean =
        """ Is `setter` a class's implementation of the trait setter of a concrete val of some
            trait that the class does not inherit, because it is overridden, by a val or parameter
            of the class or by a trait later in the linearization? Mixin then gives the class no
            getter forwarder, and hence no field, for the trait's val (see `Mixin.traitInits`).
        """
        setter.name.`is`(TraitSetterName) and:
            val getterName = setter.name.asTermName.fieldName.getterName
            setter.allOverriddenSymbols.exists: traitSetter =>
                val getter = traitSetter.accessorNamed(getterName)
                getter.exists and not Mixin.inheritsTraitGetter(setter.owner, getter)

    override def transformDefDef(tree: DefDef)(using Context): Tree =
        val sym = tree.symbol

        def newField =
            assert(not sym.hasAnnotation(defn.ScalaStaticAnnot))
            val fieldType = if (sym.isGetter): sym.info.resultType else: #[sym.isSetter]# sym.info.firstParamTypes.head
            newSymbol(owner = ctx.owner, name = sym.name.asTermName.fieldName, flags = Private | (if (sym.`is`(StableRealizable)): EmptyFlags else: Mutable), info = fieldType, coord = tree.span).withAnnotationsCarrying(sym, defn.FieldMetaAnnot, orNoneOf = defn.MetaAnnots).enteredAfter:
                thisPhase

        val NoFieldNeeded = Lazy | Deferred | JavaDefined | Inline

        def erasedBottomTree(sym: Symbol) =
            if (sym `eq` defn.NothingClass): Throw(nullLiteral)
            else if (sym `eq` defn.NullClass): nullLiteral
            else if (sym `eq` defn.BoxedUnitClass): ref(defn.BoxedUnit_UNIT)
            else:
                assert(False, s"{sym} has no erased bottom tree")
                EmptyTree

        if sym.`is`(Accessor, butNot = NoFieldNeeded):
            def adaptToField(field: Symbol, tree: Tree): Tree =
                if (tree.isEmpty): tree else: tree.ensureConforms(field.info.widen)

            def isErasableBottomField(field: Symbol, cls: Symbol): Boolean =
                not field.isVolatile and ((cls `eq` defn.NothingClass) or (cls `eq` defn.NullClass) or (cls `eq` defn.BoxedUnitClass))
                and not sym.sjsNeedsField

            if sym.isGetter:
                if sym.isConstExprFinalVal:
                    # const-expr final vals do not need to be transformed at all, and do not need a field
                    tree
                else:
                    val field = newField.asTerm
                    var rhs := tree.rhs.changeOwnerAfter(sym, field, thisPhase)
                    if (isWildcardArg(rhs)): rhs := EmptyTree
                    val fieldDef = transformFollowing(ValDef(field, adaptToField(field, rhs)))
                    val rhsClass = tree.tpt.tpe.widenDealias.classSymbol

                    val getterRhs =
                        if isErasableBottomField(field, rhsClass): erasedBottomTree(rhsClass)
                        else: transformFollowingDeep(ref(field))(using ctx.withOwner(sym))

                    val getterDef = cpy.DefDef(tree)(rhs = getterRhs)
                    sym.keepAnnotationsCarrying(thisPhase, Set(defn.GetterMetaAnnot))
                    Thicket(fieldDef, getterDef)
            else if sym.isSetter:
                if (not sym.`is`(ParamAccessor)):
                    val Literal(Constant(())) = (tree.rhs: @unchecked)  # This is intended as an assertion
                val field = sym.field
                if not field.exists:
                    # When transforming the getter, we determined that no field was needed.
                    # In that case we can keep the setter as is, with a () rhs.
                    tree
                else if isSetterForOverriddenTraitVal(sym):
                    # `field` belongs to the val or parameter that overrides the trait val, not to the
                    # trait val. We must keep the () rhs of the trait setter, otherwise the value
                    # inherited from the trait will overwrite the overriding value (which may not even
                    # have the same type). See tests/run/traitValOverriddenByParamAccessor.scala and
                    # tests/run/i25108.scala
                    tree
                else:
                    if not field.`is`(Mutable):
                        # This is a val mixed in from a trait.
                        # We make it mutable, and mark the class as needing a releaseFence() in the constructor
                        field.setFlag(Mutable)
                        myState.classesThatNeedReleaseFence += sym.owner

                    val initializer =
                        if isErasableBottomField(field, tree.termParamss.head.head.tpt.tpe.classSymbol): unitLiteral
                        else: Assign(ref(field), adaptToField(field, ref(tree.termParamss.head.head.symbol)))

                    val setterDef =
                        cpy.DefDef(tree)(rhs = transformFollowingDeep(initializer)(using ctx.withOwner(sym)))

                    sym.keepAnnotationsCarrying(thisPhase, Set(defn.SetterMetaAnnot))
                    setterDef
            else:
                # Curiously, some accessors from Scala2 have ' ' suffixes.
                # They count as neither getters nor setters.
                tree
        else: tree
