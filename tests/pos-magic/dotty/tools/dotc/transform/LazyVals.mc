# package dotty.tools.dotc
# package transform
from java.util import IdentityHashMap
from .ast import tpd
from .core.Annotations import Annotation
from .core.Constants import Constant
from .core.Contexts import *
from .core.Decorators import *
from .core.DenotTransformers import IdentityDenotTransformer
from .core.Flags import *
from .core.NameKinds import ExpandedName, LazyBitMapName, LazyLocalInitName, LazyLocalName, LazyVarHandleName
from .core.StdNames import nme
from .core.Symbols import *
from .core.Types import *
from .core import Names, StdNames
from .dotty.tools.dotc.config import Feature
from .transform.MegaPhase import MiniPhase
from scala.collection import mutable
from scala.compiletime import uninitialized

open class LazyVals extends MiniPhase, IdentityDenotTransformer:
    from .LazyVals import *
    from .tpd import cpy as _, *

    open class OffsetInfo(var defs: List[Tree], var ord: Int = 0)
    """The map contains the list of the offset trees."""

    open class VarHandleInfo(var defs: List[Tree])
    private val appendOffsetDefs = mutable.Map.empty[Symbol, OffsetInfo]
    private val appendVarHandleDefs = mutable.Map.empty[Symbol, VarHandleInfo]
    override open def phaseName: String = LazyVals.name
    override open def description: String = LazyVals.description

    override open def runsAfter: Set[String] = Set(Mixin.name, CollectNullableFields.name)
    """ List of names of phases that should have finished processing of tree
       before this phase starts processing same tree
    """

    override open def changesMembers: Boolean = True  # the phase adds lazy val accessors
    open val containerFlags: FlagSet = Synthetic | Mutable | Lazy
    open val initFlags: FlagSet = Synthetic | Method
    open val containerFlagsMask: FlagSet = Method | Lazy | Accessor | Module

    private var lazyValNullables: IdentityHashMap[Symbol, mutable.ListBuffer[Symbol]] | Null := None
    """ A map of lazy values to the fields they should null after initialization."""

    private def nullableFor(sym: Symbol)(using Context) =
        # optimisation: value only used once, we can remove the value from the map
        nullables = lazyValNullables.nn.remove(sym)
        if (nullables == None): Nil else: nullables.toList

    private def needsBoxing(tp: Type)(using Context): Boolean = tp.classSymbol.isPrimitiveValueClass

    override open def prepareForUnit(tree: Tree)(using Context): Context =
        if (lazyValNullables == None):
            lazyValNullables :=
                ctx.base.collectNullableFieldsPhase.asInstanceOf[CollectNullableFields].lazyValNullables
        ctx

    override open def transformDefDef(tree: DefDef)(using Context): Tree = transformLazyVal(tree)
    override open def transformValDef(tree: ValDef)(using Context): Tree = transformLazyVal(tree)

    open def transformLazyVal(tree: ValOrDefDef)(using Context): Tree =
        sym = tree.symbol
        if (not sym.`is`(Lazy) or sym.owner.`is`(Trait) or #[ val is accessor, lazy field will be implemented in subclass ]# (sym.isStatic and sym.`is`(Module, butNot = Method))):
            #[ static module vals are implemented in the JVM by lazy loading ]# tree
        else:
            isField = sym.owner.isClass
            if (isField):
                if sym.isAllOf(SyntheticModule) and sym.allOverriddenSymbols.isEmpty and not sym.name.`is`(ExpandedName):
                    # I am not sure what the conditions for this optimization should be.
                    # It was applied for all synthetic objects, but this is clearly false, as t704 demonstrates.
                    # It seems we have to at least exclude synthetic objects that derive from mixins.
                    # This is done by demanding that the object does not override anything.
                    # Figuring out whether a symbol implements a trait module is not so simple.
                    # For non-private trait members we can check whether there is an overridden symbol.
                    # For private trait members this does not work, since `ensureNotPrivate` in phase Mixins
                    # does change the name but does not update the owner's scope, so `allOverriddenSymbols` does
                    # not work in that case. However, we can check whether the name is an ExpandedName instead.
                    transformSyntheticModule(tree)
                else if (sym.isThreadUnsafe or ctx.settings.scalajs.value):
                    if (sym.`is`(Module) and not ctx.settings.scalajs.value):
                        report.error(em"@threadUnsafe is only supported on lazy vals", sym.srcPos)
                        transformMemberDefThreadSafe(tree)
                    else: transformMemberDefThreadUnsafe(tree)
                else: transformMemberDefThreadSafe(tree)
            else: transformLocalDef(tree)

    override open def transformTemplate(template: Template)(using Context): Tree =
        """ Append offset fields to companion objects"""
        cls = ctx.owner.asClass
        if ctx.settings.YlegacyLazyVals.value:
            match appendOffsetDefs.get(cls):
            case `None`: template
            case Some(data):
                data.defs.foreach: defin =>
                    defin.symbol.addAnnotation(Annotation(defn.ScalaStaticAnnot, defin.symbol.span))
                cpy.Template(template)(body = addInFront(data.defs, template.body))
        else:
            match appendVarHandleDefs.get(cls):
            case `None`: template
            case Some(data): cpy.Template(template)(body = addInFront(data.defs, template.body))

    private def addInFront(prefix: List[Tree], stats: List[Tree]) =
        match stats:
        case first :: rest if isSuperConstrCall(first): first :: prefix ::: rest
        case _: prefix ::: stats

    open def transformSyntheticModule(tree: ValOrDefDef)(using Context): Thicket =
        """ Make an eager val that would implement synthetic module.
           Eager val ensures thread safety and has less code generated.
        """
        sym = tree.symbol

        holderSymbol =
            newSymbol(sym.owner, LazyLocalName.fresh(sym.asTerm.name), Synthetic, sym.info.widen.resultType).enteredAfter:
                self

        field = ValDef(holderSymbol, tree.rhs.changeOwnerAfter(sym, holderSymbol, self))
        getter = DefDef(sym.asTerm, ref(holderSymbol))
        Thicket(field, getter)

    open def transformLocalDef(x: ValOrDefDef)(using Context): Thicket =
        """ Desugar a local `lazy val x: Int = <RHS>` into:

            ```
            val x$lzy = new scala.runtime.LazyInt()

            def x$lzycompute(): Int = x$lzy.synchronized {
              if (x$lzy.initialized()) x$lzy.value()
              else x$lzy.initialize(<RHS>)
                // TODO: Implement Unit-typed lazy val optimization described below
                // for a Unit-typed lazy val, this becomes `{ rhs ; x$lzy.initialize() }`
                // to avoid passing around BoxedUnit
            }

            def x(): Int = if (x$lzy.initialized()) x$lzy.value() else x$lzycompute()
            ```
        """
        xname = x.name.asTermName
        tpe = x.tpe.widen.resultType.widen
        # val x$lzy = new scala.runtime.LazyInt()
        holderName = LazyLocalName.fresh(xname)
        holderImpl = defn.LazyHolder()(tpe.typeSymbol)

        holderSymbol =
            newSymbol(x.symbol.owner, holderName, containerFlags, holderImpl.typeRef, coord = x.span)

        holderTree = ValDef(holderSymbol, New(holderImpl.typeRef, Nil))
        holderRef = ref(holderSymbol)
        getValue = holderRef.select(lazyNme.value).ensureApplied.withSpan(x.span)
        initialized = holderRef.select(lazyNme.initialized).ensureApplied
        # def x$lzycompute(): Int = x$lzy.synchronized {
        #   if (x$lzy.initialized()) x$lzy.value()
        #   else x$lzy.initialize(<RHS>)
        # }
        initName = LazyLocalInitName.fresh(xname)
        initSymbol = newSymbol(x.symbol.owner, initName, initFlags, MethodType(Nil, tpe), coord = x.span)
        rhs = x.rhs.changeOwnerAfter(x.symbol, initSymbol, self)
        initialize = holderRef.select(lazyNme.initialize).appliedTo(rhs)

        initBody =
            holderRef.select(defn.Object_synchronized).appliedToType(tpe).appliedTo:
                If(initialized, getValue, initialize).ensureConforms(tpe)

        initTree = DefDef(initSymbol, initBody)
        # def x(): Int = if (x$lzy.initialized()) x$lzy.value() else x$lzycompute()
        accessorBody = If(initialized, getValue, ref(initSymbol).ensureApplied).ensureConforms(tpe)
        accessor = DefDef(x.symbol.asTerm, accessorBody)
        report.debuglog(s"found a lazy val {x.show},\nrewrote with {holderTree.show}")
        Thicket(holderTree, initTree, accessor)

    override open def transformStats(trees: List[tpd.Tree])(using Context): List[Tree] =
        # backend requires field usage to be after field definition
        # need to bring containers to start of method
        # Filtering out Touched is not required currently, as there are no LazyTypes involved here
        # but just to be more safe
        val (holders, stats) = trees.partition(_.symbol.flags.&~(Touched) == containerFlags)
        holders ::: stats

    private def nullOut(nullables: List[Symbol])(using Context): List[Tree] =
        nullables.map: field =>
            assert(field.isField)
            field.setFlag(Mutable)
            ref(field).becomes(nullLiteral)

    private def mkContainerTree(x: ValOrDefDef, tpe: Type, isVolatile: Boolean)(using Context): ValDef =
        """Creates a ValDef used as the underlying var,
           and also returns the term name as it's later needed as a TermName (and not just any symbol name)
        """
        claz = x.symbol.owner.asClass
        #val tpe = if isVolatile then defn.ObjectType else x.tpe.widen.resultType.widen
        containerName = LazyLocalName.fresh(x.name.asTermName)

        containerSymbol =
            newSymbol(claz, containerName, x.symbol.flags &~ containerFlagsMask | containerFlags | Private, tpe, coord = x.symbol.coord).enteredAfter:
                self

        # Keep field annotations like @transient, see scala/scala3#23487
        for a in x.symbol.annotations:
            if a.hasOneOfMetaAnnotation(Set(defn.FieldMetaAnnot)): containerSymbol.addAnnotation(a)
        if isVolatile:
            containerSymbol.addAnnotation(Annotation(defn.VolatileAnnot, containerSymbol.span))
            # for the thread-safe implementation, the generated symbol must not be static or the CAS operations won't work, see scala/scala3#16800
            containerSymbol.removeAnnotation(defn.ScalaStaticAnnot)
        ValDef(containerSymbol, defaultValue(tpe))

    open def mkThreadUnsafeDef(sym: Symbol, flag: Symbol, target: Symbol, rhs: Tree)(using Context): DefDef =
        """ Create thread-unsafe lazy accessor equivalent to such code
           ```
           def methodSymbol() = {
             if (!flag) {
               target = rhs
               flag = true
               nullable = null
             }
             target
           }
           ```
        """
        targetRef = ref(target)
        flagRef = ref(flag)

        stats =
            targetRef.becomes(rhs) :: flagRef.becomes(Literal(Constant(True))) :: nullOut(nullableFor(sym))

        init =
            If(
                flagRef.ensureApplied.select(nme.UNARY_!).ensureApplied,
                Block(stats.init, stats.last),
                unitLiteral
            )

        DefDef(sym.asTerm, Block(List(init), targetRef.ensureApplied))

    open def mkDefThreadUnsafeNonNullable(sym: Symbol, target: Symbol, rhs: Tree)(using Context): DefDef =
        """ Create thread-unsafe lazy accessor for not-nullable types  equivalent to such code
           ```
           def methodSymbol() = {
             if (target eq null) {
               target = rhs
               nullable = null
             }
             target
           }
           ```
        """
        targetRef = ref(target)
        stats = targetRef.becomes(rhs) :: nullOut(nullableFor(sym))

        init =
            If(targetRef.select(nme.eq).appliedTo(nullLiteral), Block(stats.init, stats.last), unitLiteral)

        DefDef(sym.asTerm, Block(List(init), targetRef.ensureApplied))

    open def transformMemberDefThreadUnsafe(x: ValOrDefDef)(using Context): Thicket =
        containerTree = mkContainerTree(x, x.tpe.widen.resultType.widen, isVolatile = False)
        if (x.tpe.isNotNull and containerTree.rhs.tpe <:< defn.ObjectType):
            # can use 'null' value instead of flag
            Thicket(containerTree, mkDefThreadUnsafeNonNullable(x.symbol, containerTree.symbol, x.rhs))
        else:
            flagName = LazyBitMapName.fresh(x.name.asTermName)

            flagSymbol =
                newSymbol(x.symbol.owner, flagName, containerFlags | Private, defn.BooleanType).enteredAfter(self)

            flag = ValDef(flagSymbol, Literal(Constant(False)))
            Thicket(containerTree, flag, mkThreadUnsafeDef(x.symbol, flagSymbol, containerTree.symbol, x.rhs))

    open def mkThreadSafeDef(memberDef: ValOrDefDef, claz: ClassSymbol, target: Symbol, varHandle: Tree, thiz: Tree)(using Context): (DefDef, DefDef) =
        """Create a threadsafe lazy accessor and function that computes the field's value. `Evaluating` and
           `NullValue` are represented by `object`s and `Waiting` by a class that allows awaiting the completion
           of the evaluation. Note that since tail-recursive functions are transformed *before* lazy-vals,
           this implementation does involve explicit while loop. `PatternMatcher` is coming before `LazyVals`,
           therefore the pattern matching is implemented using if-s.

           ```
           private @volatile var _x: AnyRef = null

           def x: A =
             val result = _x
             if result.isInstanceOf[A] then
               result // possible unboxing applied here
             else if result.eq(NullValue) then
               null // possible unboxing applied here
             else
               x_compute() // possible unboxing applied here

           private def x_compute(): AnyRef =
             while <EmptyTree> do
               val current: AnyRef = _x
               if current.eq(null) then
                 if CAS(_x, null, Evaluating) then
                   var resultNullable: AnyRef = null
                   var result: AnyRef = null
                   try
                     resultNullable = rhs
                     nullable = null // nulls out the nullable fields used only in initialization
                     if resultNullable.eq(null) then
                       result = NullValue
                     else
                       result = resultNullable
                   finally
                      if !CAS(_x, Evaluating, result) then
                        val lock = _x.asInstanceOf[Waiting]
                        CAS(_x, lock, result)
                        lock.release()
                   return resultNullable
               else
                 if current.isInstanceOf[LazyValControlState] then
                   if current.eq(Evaluating) then // To avoid creating Waiting instance
                     CAS(current, current, new Waiting)
                   else if current.isInstanceOf[Waiting] then
                     current.asInstanceOf[Waiting].await()
                   else return null
                 else
                   return current
             end while
            * ```

           @param memberDef     the transformed lazy field member definition
           @param claz          the class containing this lazy val field
           @param target        the target synthetic field
           @param varHandle     the VarHandle of the field
           @param thiz          a reference to the transformed class
        """
        tp = memberDef.tpe.widenDealias.resultType.widenDealias
        waiting = ref(defn.LazyValsWaitingState)
        controlState = ref(defn.LazyValsControlState)
        evaluating = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.evaluating)
        nullValue = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.nullValue)

        casFlag =
            typer.Applications.retypeSignaturePolymorphicFn(
                #[ must be retyped to avoid wrapping into Array[Object] ]# Select(varHandle, lazyNme.compareAndSet),
                MethodType(List(defn.ObjectType, defn.ObjectType, defn.ObjectType), defn.BooleanType)
            )

        accessorMethodSymbol = memberDef.symbol.asTerm
        lazyInitMethodName = LazyLocalInitName.fresh(memberDef.name.asTermName)

        lazyInitMethodSymbol =
            newSymbol(
                claz,
                lazyInitMethodName,
                Synthetic | Method | Private,
                MethodType(Nil)(_ => Nil, _ => defn.ObjectType)
            )

        rhs = memberDef.rhs
        rhsMappedOwner = rhs.changeOwnerAfter(memberDef.symbol, lazyInitMethodSymbol, self)
        valueSymbol = newSymbol(accessorMethodSymbol, lazyNme.result, Synthetic, defn.ObjectType)

        immediateValueCondition =
            if (defn.LazyValsControlState.isSubClass(tp.classSymbol)):
                ref(valueSymbol).select(defn.Any_!=).appliedTo(nullLiteral).select(nme.And).appliedTo:
                    ref(valueSymbol).select(defn.Any_isInstanceOf).appliedToType(defn.LazyValsControlState.typeRef).select(nme.UNARY_!).appliedToNone
            else: ref(valueSymbol).select(defn.Any_isInstanceOf).appliedToType(tp)

        accessorBody =  # else return x_compute()
            Block(
                ValDef(valueSymbol, ref(target)) :: Nil,
                If(#[ if _x != null && !_x.isInstanceOf[LazyValControlState] then ]# immediateValueCondition, ref(valueSymbol).ensureConforms(tp), #[ then return _x.asInstanceOf[A] ]# If(ref(valueSymbol).select(defn.Object_eq).appliedTo(nullValue), nullLiteral.ensureConforms(tp), ref(lazyInitMethodSymbol).ensureApplied.ensureConforms(tp)))
            )

        accessorDef = DefDef(accessorMethodSymbol, accessorBody)

        # if observed a null (uninitialized) value
        initialize =
            # var result: AnyRef
            resSymbNullable =
                newSymbol(lazyInitMethodSymbol, lazyNme.resultNullable, Synthetic | Mutable, defn.ObjectType)

            resSymb = newSymbol(lazyInitMethodSymbol, lazyNme.result, Synthetic | Mutable, defn.ObjectType)

            # releasing block in finally
            lockRel =
                lockSymb = newSymbol(lazyInitMethodSymbol, lazyNme.lock, Synthetic, waiting.typeOpt)
                Block(
                    ValDef(lockSymb, ref(target).cast(waiting.typeOpt)) :: casFlag.appliedTo(thiz, ref(lockSymb), ref(resSymb)) :: Nil,
                    ref(lockSymb).select(lazyNme.RLazyVals.waitingRelease).ensureApplied
                )

            # finally block
            fin =
                If(
                    casFlag.appliedTo(thiz, evaluating, ref(resSymb)).select(nme.UNARY_!).appliedToNone,
                    lockRel,
                    unitLiteral
                )

            # entire try block
            evaluate =  # try result = rhs
                Try(
                    Block((Assign(ref(resSymbNullable), if needsBoxing(tp) and rhsMappedOwner != EmptyTree: rhsMappedOwner.ensureConforms(defn.boxedType(tp)) else: rhsMappedOwner) :: If(ref(resSymbNullable).select(defn.Object_eq).appliedTo(nullLiteral), Assign(ref(resSymb), nullValue), Assign(ref(resSymb), ref(resSymbNullable))) :: Nil) ::: nullOut(nullableFor(accessorMethodSymbol)), unitLiteral),
                    Nil,
                    fin
                )

            # if CAS(_, null, Evaluating)
            If(casFlag.appliedTo(thiz, nullLiteral, evaluating), Block(ValDef(resSymb, nullLiteral) :: ValDef(resSymbNullable, nullLiteral) :: evaluate :: Nil, #[ var result: AnyRef = null ]# Return(ref(resSymbNullable), lazyInitMethodSymbol)), unitLiteral).withType:
                defn.UnitType

        current = newSymbol(lazyInitMethodSymbol, lazyNme.current, Synthetic, defn.ObjectType)

        # if a control state

        # if is Evaluating then CAS(_, Evaluating, new Waiting)

        # if not Evaluating

        # if is waiting

        # if not a control state
        ifNotUninitialized =
            If(
                ref(current).select(defn.Any_isInstanceOf).appliedToTypeTree(controlState),
                If(ref(current).select(defn.Object_eq).appliedTo(evaluating), Block(casFlag.appliedTo(thiz, ref(current), Select(New(waiting), StdNames.nme.CONSTRUCTOR).ensureApplied) :: Nil, unitLiteral), If(ref(current).select(defn.Any_isInstanceOf).appliedToTypeTree(waiting), ref(current).select(defn.Any_asInstanceOf).appliedToTypeTree(waiting).select(lazyNme.RLazyVals.waitingAwaitRelease, _.info.paramInfoss.exists(_.size == 0)).ensureApplied, Return(nullLiteral, lazyInitMethodSymbol))),
                Return(ref(current), lazyInitMethodSymbol)
            )

        initBody =
            Block(
                ValDef(current, ref(target)) :: Nil,
                If(ref(current).select(defn.Object_eq).appliedTo(nullLiteral), initialize, ifNotUninitialized).withType(defn.UnitType)
            )

        initMainLoop = WhileDo(EmptyTree, initBody)  # becomes: while (true) do { body }
        initMethodDef = DefDef(lazyInitMethodSymbol, initMainLoop)
        (accessorDef, initMethodDef)

    open def transformMemberDefThreadSafe(x: ValOrDefDef)(using Context): Thicket =
        assert(not x.symbol.isMutableVarOrAccessor)
        if ctx.settings.YlegacyLazyVals.value: transformMemberDefThreadSafeLegacy(x)
        else: transformMemberDefThreadSafeNew(x)

    open def transformMemberDefThreadSafeNew(x: ValOrDefDef)(using Context): Thicket =
        from .dotty.tools.dotc.core.Flags import *
        claz = x.symbol.owner.asClass
        thizClass = Literal(Constant(claz.info))
        containerTree = mkContainerTree(x, defn.ObjectType, isVolatile = True)
        containerName = containerTree.symbol.name.asTermName

        # create a VarHandle for this lazy val
        val varHandleSymbol: TermSymbol =
            newSymbol(claz, LazyVarHandleName(containerName), Private | Synthetic, defn.VarHandleClass.typeRef).enteredAfter:
                self

        varHandleSymbol.addAnnotation(Annotation(defn.ScalaStaticAnnot, varHandleSymbol.span))

        getVarHandle =
            ref(defn.MethodHandlesClass).select(defn.MethodHandles_lookup).appliedToNone.select(defn.MethodHandlesLookup_FindVarHandle).appliedTo(
                thizClass,
                Literal(Constant(containerName.mangledString)),
                Literal(Constant(defn.ObjectType))
            )

        varHandleTree = ValDef(varHandleSymbol, getVarHandle)
        varHandle = ref(varHandleSymbol)
        varHandleInfo = appendVarHandleDefs.getOrElseUpdate(claz, new VarHandleInfo(Nil))
        varHandleInfo.defs := varHandleTree :: varHandleInfo.defs
        swapOver = This(claz)
        val (accessorDef, initMethodDef) =
            mkThreadSafeDef(x, claz, containerTree.symbol, varHandle, swapOver)
        Thicket(containerTree, accessorDef, initMethodDef)

    open def mkThreadSafeDefLegacy(methodSymbol: TermSymbol, claz: ClassSymbol, ord: Int, target: Symbol, rhs: Tree, tp: Type, offset: Tree, getFlag: Tree, stateMask: Tree, casFlag: Tree, setFlagState: Tree, waitOnLock: Tree)(using Context): DefDef =
        """ Create a threadsafe lazy accessor equivalent to such code
           ```
           def methodSymbol(): Int = {
             while (true) {
               val flag = LazyVals.get(this, bitmap_offset)
               val state = LazyVals.STATE(flag, <field-id>)

               if (state == <state-3>) {
                 return value_0
               } else if (state == <state-0>) {
                 if (LazyVals.CAS(this, bitmap_offset, flag, <state-1>, <field-id>)) {
                   try {
                     val result = <RHS>
                     value_0 = result
                     nullable = null
                     LazyVals.setFlag(this, bitmap_offset, <state-3>, <field-id>)
                     return result
                   }
                   catch {
                     case ex =>
                       LazyVals.setFlag(this, bitmap_offset, <state-0>, <field-id>)
                       throw ex
                   }
                 }
               } else /* if (state == <state-1> || state == <state-2>) */ {
                 LazyVals.wait4Notification(this, bitmap_offset, flag, <field-id>)
               }
             }
           }
           ```
        """
        initState = Literal(Constant(0))
        computeState = Literal(Constant(1))
        computedState = Literal(Constant(3))
        thiz = This(claz)
        fieldId = Literal(Constant(ord))
        flagSymbol = newSymbol(methodSymbol, lazyNme.flag, Synthetic, defn.LongType)
        flagDef = ValDef(flagSymbol, getFlag.appliedTo(thiz, offset))
        flagRef = ref(flagSymbol)
        stateSymbol = newSymbol(methodSymbol, lazyNme.state, Synthetic, defn.LongType)
        stateDef = ValDef(stateSymbol, stateMask.appliedTo(ref(flagSymbol), Literal(Constant(ord))))
        stateRef = ref(stateSymbol)

        compute =
            resultSymbol = newSymbol(methodSymbol, lazyNme.result, Synthetic, tp)
            resultRef = ref(resultSymbol)

            stats =
                (ValDef(resultSymbol, rhs) :: ref(target).becomes(resultRef) :: (nullOut(nullableFor(methodSymbol)) :+ setFlagState.appliedTo(thiz, offset, computedState, fieldId)))

            Block(stats, Return(resultRef, methodSymbol))

        retryCase =
            caseSymbol = newSymbol(methodSymbol, nme.DEFAULT_EXCEPTION_NAME, SyntheticCase, defn.ThrowableType)
            triggerRetry = setFlagState.appliedTo(thiz, offset, initState, fieldId)
            CaseDef(
                Bind(caseSymbol, ref(caseSymbol)),
                EmptyTree,
                Block(List(triggerRetry), Throw(ref(caseSymbol)))
            )

        initialize =
            If(
                casFlag.appliedTo(thiz, offset, flagRef, computeState, fieldId),
                Try(compute, List(retryCase), EmptyTree),
                unitLiteral
            )

        condition =
            If(
                stateRef.equal(computedState),
                Return(ref(target), methodSymbol),
                If(stateRef.equal(initState), initialize, waitOnLock.appliedTo(thiz, offset, flagRef, fieldId))
            )

        loop = WhileDo(EmptyTree, Block(List(flagDef, stateDef), condition))
        DefDef(methodSymbol, loop)

    open def transformMemberDefThreadSafeLegacy(x: ValOrDefDef)(using Context): Thicket =
        tpe = x.tpe.widen.resultType.widen
        claz = x.symbol.owner.asClass
        thizClass = Literal(Constant(claz.info))
        getOffset = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.getOffset)
        getOffsetStatic = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.getOffsetStatic)
        var offsetSymbol: TermSymbol | Null := None
        var flag: Tree := EmptyTree
        var ord := 0

        def offsetName(id: Int) =
            s"{StdNames.nme.LAZY_FIELD_OFFSET}{if (x.symbol.owner.`is`(Module)): "_m_" else: ""}{id}".toTermName

        # compute or create appropriate offsetSymbol, bitmap and bits used by current ValDef
        match appendOffsetDefs.get(claz):
        case Some(info):
            flagsPerLong = (64 / scala.runtime.LazyVals.BITS_PER_LAZY_VAL).toInt
            info.ord += 1
            ord := info.ord % flagsPerLong
            id = info.ord / flagsPerLong
            offsetById = offsetName(id)
            if (ord != 0):  # need to create a new flag
                #[ there are unused bits in already existing flag ]# offsetSymbol :=
                    claz.info.decl(offsetById).suchThat(sym => sym.`is`(Synthetic) and sym.isTerm).symbol.asTerm
            else:
                offsetSymbol := newSymbol(claz, offsetById, Synthetic, defn.LongType).enteredAfter(self)
                offsetSymbol.addAnnotation(Annotation(defn.ScalaStaticAnnot, offsetSymbol.span))
                flagName = LazyBitMapName.fresh(id.toString.toTermName)
                flagSymbol = newSymbol(claz, flagName, containerFlags, defn.LongType).enteredAfter(self)
                flag := ValDef(flagSymbol, Literal(Constant((0: Long))))

                fieldTree =
                    thizClass.select(lazyNme.RLazyVals.getDeclaredField).appliedTo(Literal(Constant(flagName.toString)))

                offsetTree = ValDef(offsetSymbol, getOffsetStatic.appliedTo(fieldTree))
                info.defs := offsetTree :: info.defs
        case `None`:
            offsetSymbol := newSymbol(claz, offsetName(0), Synthetic, defn.LongType).enteredAfter(self)
            offsetSymbol.addAnnotation(Annotation(defn.ScalaStaticAnnot, offsetSymbol.span))
            flagName = LazyBitMapName.fresh("0".toTermName)
            flagSymbol = newSymbol(claz, flagName, containerFlags, defn.LongType).enteredAfter(self)
            flag := ValDef(flagSymbol, Literal(Constant((0: Long))))

            fieldTree =
                thizClass.select(lazyNme.RLazyVals.getDeclaredField).appliedTo(Literal(Constant(flagName.toString)))

            offsetTree = ValDef(offsetSymbol, getOffsetStatic.appliedTo(fieldTree))
            appendOffsetDefs += (claz, new OffsetInfo(List(offsetTree), ord))
        containerName = LazyLocalName.fresh(x.name.asTermName)

        containerSymbol =
            newSymbol(claz, containerName, x.symbol.flags &~ containerFlagsMask | containerFlags, tpe, coord = x.symbol.coord).enteredAfter:
                self

        containerTree = ValDef(containerSymbol, defaultValue(tpe))
        offset = ref(offsetSymbol)
        getFlag = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.get)
        setFlag = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.setFlag)
        wait = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.wait4Notification)
        state = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.state)
        cas = Select(ref(defn.LazyValsModule), lazyNme.RLazyVals.cas)

        accessor =
            mkThreadSafeDefLegacy(
                x.symbol.asTerm,
                claz,
                ord,
                containerSymbol,
                x.rhs,
                tpe,
                offset,
                getFlag,
                state,
                cas,
                setFlag,
                wait
            )

        if (flag `eq` EmptyTree): Thicket(containerTree, accessor)
        else: Thicket(containerTree, flag, accessor)

object LazyVals:
    val name: String = "lazyVals"
    val description: String = "expand lazy vals"

    object lazyNme:
        from .Names import TermName

        object RLazyVals:
            import scala.runtime.LazyVals.Names as N
            val waitingAwaitRelease: TermName = "await".toTermName
            val waitingRelease: TermName = "countDown".toTermName
            val evaluating: TermName = "Evaluating".toTermName
            val nullValue: TermName = "NullValue".toTermName
            val get: TermName = N.get.toTermName
            val setFlag: TermName = N.setFlag.toTermName
            val wait4Notification: TermName = N.wait4Notification.toTermName
            val state: TermName = N.state.toTermName
            val cas: TermName = N.cas.toTermName
            val getOffset: TermName = N.getOffset.toTermName
            val getOffsetStatic: TermName = "getOffsetStatic".toTermName
            val getDeclaredField: TermName = "getDeclaredField".toTermName

        val flag: TermName = "flag".toTermName
        val state: TermName = "state".toTermName
        val result: TermName = "result".toTermName
        val resultNullable: TermName = "resultNullable".toTermName
        val value: TermName = "value".toTermName
        val initialized: TermName = "initialized".toTermName
        val initialize: TermName = "initialize".toTermName
        val retry: TermName = "retry".toTermName
        val current: TermName = "current".toTermName
        val lock: TermName = "lock".toTermName
        val discard: TermName = "discard".toTermName
        val compareAndSet: TermName = "compareAndSet".toTermName
