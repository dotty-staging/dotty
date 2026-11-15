# package dotty.tools
# package dotc
# package transform
from ast import Trees
from core.Phases import *
from core.DenotTransformers import *
from core.Denotations import *
from core.SymDenotations import *
from core.Symbols import *
from core.Contexts import *
from core.Types import *
from core.Names import *
from core.StdNames import *
from core.NameOps import *
from core.Periods import currentStablePeriod
from core.NameKinds import AdaptedClosureName, BodyRetainerName, DirectMethName, IndirectBodyRetainerSuffix
from core.Scopes import newScopeWith
from core.Decorators import *
from core.Constants import *
from core.Definitions import *
from core.Annotations import BodyAnnotation
from core import MissingType
from typer import NoChecking
from inlines import Inlines
from typer.ProtoTypes import *
from typer.ErrorReporting import errorTree
from core.TypeErasure import *
from core.Decorators import *
from dotty.tools.dotc.ast import tpd, untpd
from ast import TreeTypeMap
from dotty.tools.dotc.core import Constants, Flags
from ValueClasses import *
from ContextFunctionResults import *
from ExplicitOuter import *
from core import Mode
from util import Property
from reporting import *
from scala.annotation import tailrec
from dotty.tools.dotc.ast.tpd import *

class Erasure extends Phase, DenotTransformer:
    override def phaseName: String = Erasure.name
    override def description: String = Erasure.description

    override def runsAfter: Set[String] = Set(InterceptedMethods.name, ElimRepeated.name)
    """ List of names of phases that should precede this phase"""

    override def changesMembers: Boolean = True  # the phase adds bridges
    override def changesParents: Boolean = True  # the phase drops Any

    def transform(ref: SingleDenotation)(using Context): SingleDenotation =
        try:
            match ref:
            case (ref: SymDenotation):
                def isCompacted(symd: SymDenotation) =
                    symd.isAnonymousFunction and:
                        match atPhase(ctx.phase.next)(symd.info):
                        case MethodType(nme.ALLARGS :: Nil): True
                        case _: False

                def erasedName =
                    if ref.`is`(Flags.Method) and contextResultsAreErased(ref.symbol) and (ref.owner.`is`(Flags.Trait) or ref.symbol.allOverriddenSymbols.hasNext):
                        # Add a `$direct` to prevent this method from having the same signature
                        # as a method it overrides. We need a bridge between the
                        # two methods, so they are not allowed to already override after erasure.
                        DirectMethName(ref.targetName.asTermName)
                    else: ref.targetName

                assert(ctx.phase == self, s"transforming {ref} at {ctx.phase}")
                if (ref.symbol `eq` defn.ObjectClass):
                    # After erasure, all former Any members are now Object members
                    val ClassInfo(pre, _, ps, decls, selfInfo) = (ref.info: @unchecked)
                    val extendedScope = decls.cloneScope
                    for decl in defn.AnyClass.classInfo.decls: if not decl.isConstructor: extendedScope.enter(decl)
                    ref.copySymDenotation(info = transformInfo(ref.symbol, ClassInfo(pre, defn.ObjectClass, ps, extendedScope, selfInfo)))
                else:
                    val oldSymbol = ref.symbol

                    val newSymbol =
                        if ((oldSymbol.owner `eq` defn.AnyClass) and oldSymbol.isConstructor):
                            #assert(false)
                            defn.ObjectClass.primaryConstructor
                        else: oldSymbol

                    val oldOwner = ref.owner
                    val newOwner = if oldOwner == defn.AnyClass: defn.ObjectClass else: oldOwner
                    val oldName = ref.name
                    val newName = erasedName
                    val oldInfo = ref.info
                    var newInfo := transformInfo(oldSymbol, oldInfo)
                    val oldFlags = ref.flags

                    var newFlags :=
                        if oldSymbol.`is`(Flags.TermParam) and isCompacted(oldSymbol.owner.denot): oldFlags &~ Flags.Param
                        else: oldFlags

                    val oldAnnotations = ref.annotations
                    var newAnnotations := oldAnnotations
                    if oldSymbol.isRetainedInlineMethod:
                        newFlags := newFlags &~ Flags.Inline
                        newAnnotations := newAnnotations.filterConserve(not _.isInstanceOf[BodyAnnotation])
                    # TODO: define derivedSymDenotation?
                    if ref.`is`(Flags.PackageClass) or not ref.isClass and (oldSymbol `eq` newSymbol) and (oldOwner `eq` newOwner) and (oldName `eq` newName) and (oldInfo `eq` newInfo) and (oldFlags == newFlags) and (oldAnnotations `eq` newAnnotations):  # non-package classes are always copied since their base types change
                        ref
                    else:
                        ref.copySymDenotation(
                            symbol = newSymbol,
                            owner = newOwner,
                            name = newName,
                            initFlags = newFlags,
                            info = newInfo,
                            annotations = newAnnotations
                        )
            case (ref: JointRefDenotation):
                new UniqueRefDenotation(
                    ref.symbol,
                    transformInfo(ref.symbol, ref.symbol.info),
                    currentStablePeriod,
                    ref.prefix
                )
            case _: ref.derivedSingleDenotation(ref.symbol, transformInfo(ref.symbol, ref.symbol.info))
        except MissingType as ex:
            # Handle missing types from dependencies (e.g., JDK version mismatch)
            report.error(ex.toMessage, ref.symbol.srcPos)
            ref  # Keep old denotation on error

    private val eraser = new Erasure.Typer(self)

    #[protected]# def run(using Context): Unit =
        val unit = ctx.compilationUnit
        unit.tpdTree := eraser.typedExpr(unit.tpdTree)(using ctx.fresh.setTyper(eraser).setPhase(self.next))

    private def erasedClassInfo(cls: ClassSymbol)(using Context) =
        """ erased classes get erased to empty traits with Object as parent and an empty constructor"""
        cls.classInfo.derivedClassInfo(
            declaredParents = defn.ObjectClass.typeRef :: Nil,
            decls = newScopeWith(newConstructor(cls, Flags.EmptyFlags, Nil, Nil))
        )

    override def checkPostCondition(tree: tpd.Tree)(using Context): Unit =
        assertErased(tree)
        match tree:
        case (_: tpd.Import): assert(False, i"illegal tree: {tree}")
        case (res: tpd.This):
            assert(
                not ExplicitOuter.referencesOuter(ctx.owner.lexicallyEnclosingClass, res),
                i"Reference to {res} from {ctx.owner.showLocated}"
            )
        case (ret: tpd.Return):
            # checked only after erasure, as checking before erasure is complicated
            # due presence of type params in returned types
            val `from` = if (ret.`from`.isEmpty): ctx.owner.enclosingMethod else: ret.`from`.symbol
            val rType = `from`.info.finalResultType
            assert(
                ret.expr.tpe <:< rType,
                i"Returned value:{ret.expr}  does not conform to result type({ret.expr.tpe.widen} of method {`from`}"
            )
        case _: ()

    def assertErased(tree: tpd.Tree)(using Context): Unit =
        """ Assert that tree type and its widened underlying type are erased.
            Also assert that term refs have fixed symbols (so we are sure
            they need not be reloaded using member; this would likely fail as signatures
            may change after erasure).
        """
        assertErased(tree.typeOpt, tree)
        if (not defn.isPolymorphicAfterErasure(tree.symbol)): assertErased(tree.typeOpt.widen, tree)
        if (ctx.mode.isExpr):
            match tree.tpe:
            case (ref: TermRef):
                assert(
                    ref.denot.isInstanceOf[SymDenotation] or ref.denot.isInstanceOf[UniqueRefDenotation],
                    i"non-sym type {ref} of class {ref.getClass} with denot of class {ref.denot.getClass} of {tree}"
                )
            case _: ()

    def assertErased(tp: Type, tree: tpd.Tree = tpd.EmptyTree)(using Context): Unit =
        def isAllowed(cls: Symbol, sourceName: String) =
            tp.typeSymbol == cls and ctx.compilationUnit.source.name == sourceName

        assert(
            isErasedType(tp) or isAllowed(defn.AnyValClass, "AnyVal.scala") or isAllowed(defn.ArrayClass, "Array.scala") or isAllowed(defn.TupleClass, "Tuple.scala") or isAllowed(defn.NonEmptyTupleClass, "Tuple.scala") or isAllowed(defn.PairClass, "Tuple.scala") or isAllowed(defn.PureClass, #[ caps/ ]# "Pure.scala"),
            i"The type {tp} - {tp.toString} of class {tp.getClass} of tree {tree} : {tree.tpe} / {tree.getClass} is illegal after erasure, phase = {ctx.phase.prev}"
        )

object Erasure:
    from tpd import *
    from TypeTestsCasts import *
    val name: String = "erasure"
    val description: String = "rewrite types to JVM model"

    private val BunchedArgs = new Property.Key[Unit]
    """ An attachment on Apply nodes indicating that multiple arguments
        are passed in a single array. This occurs only if the function
        implements a FunctionXXL apply.
    """

    def partialApply(fn: Tree, args: List[Tree])(using Context): Tree =
        untpd.Apply(fn, args.toList).withType(applyResultType(fn.tpe.widen.asInstanceOf[MethodType], args))
    """ An Apply node which might still be missing some arguments"""

    private def applyResultType(mt: MethodType, args: List[Tree])(using Context): Type =
        """ The type of an Apply node which might still be missing some arguments"""
        if mt.paramInfos.length <= args.length: mt.resultType
        else: MethodType(mt.paramInfos.drop(args.length), mt.resultType)

    def expandedMethodType(mt: MethodType, origFun: Tree)(using Context): MethodType =
        """ The method type corresponding to `mt`, except that bunched parameters
            are expanded. The expansion is determined using the original function
            tree `origFun` which has a type that is not yet converted to a type
            with bunched arguments.
        """
        match mt.paramInfos:
        case JavaArrayType(elemType) :: Nil if elemType.isRef(defn.ObjectClass):
            val origArity = totalParamCount(origFun.symbol)(using preErasureCtx)
            if origArity > MaxImplementedFunctionArity:
                MethodType(List.fill(origArity)(defn.ObjectType), mt.resultType)
            else: mt
        case _: mt

    object Boxing:
        def isUnbox(sym: Symbol)(using Context): Boolean =
            sym.name == nme.unbox and sym.owner.linkedClass.isPrimitiveValueClass

        def isBox(sym: Symbol)(using Context): Boolean =
            sym.name == nme.box and sym.owner.linkedClass.isPrimitiveValueClass

        def boxMethod(cls: ClassSymbol)(using Context): Symbol = cls.linkedClass.info.member(nme.box).symbol

        def unboxMethod(cls: ClassSymbol)(using Context): Symbol =
            cls.linkedClass.info.member(nme.unbox).symbol

        private def safelyRemovableUnboxArg(tree: Tree)(using Context): Tree =
            """ Isf this tree is an unbox operation which can be safely removed
                when enclosed in a box, the unboxed argument, otherwise EmptyTree.
                Note that one can't always remove a Box(Unbox(x)) combination because the
                process of unboxing x may lead to throwing an exception.
                This is important for specialization: calls to the super constructor should not box/unbox specialized
                fields (see TupleX). (ID)
            """
            match tree:
            case Apply(fn, arg :: Nil) if isUnbox(fn.symbol) and defn.ScalaBoxedClasses().contains(arg.tpe.typeSymbol):
                arg
            case _: EmptyTree

        def constant(tree: Tree, const: Tree)(using Context): Tree =
            (if (isPureExpr(tree)): const else: Block(tree :: Nil, const)).withSpan(tree.span)

        def box(tree: Tree, target: => String = "")(using Context): Tree =
            trace(i"boxing {tree.showSummary()}: {tree.tpe} into {target}"):
                match tree.tpe.widen:
                case ErasedValueType(tycon, _):
                    val cls = tycon.symbol.asClass
                    val underlying = underlyingOfValueClass(cls)
                    val ctor = cls.primaryConstructor
                    val arg = cast(tree, underlying)
                    match transformInfo(ctor, ctor.info):
                    case (mt: MethodType) if mt.paramInfos.nonEmpty:
                        New(tycon, adaptToType(arg, mt.paramInfos.head) :: Nil)
                    case _: New(tycon, arg :: Nil)
                case tp:
                    val cls = tp.classSymbol
                    if (cls `eq` defn.UnitClass): constant(tree, ref(defn.BoxedUnit_UNIT))  # a non-terminating expression doesn't need boxing
                    else if (cls `eq` defn.NothingClass): tree
                    else:
                        assert(cls `ne` defn.ArrayClass)
                        val arg = safelyRemovableUnboxArg(tree)
                        if (arg.isEmpty): ref(boxMethod(cls.asClass)).appliedTo(tree)
                        else:
                            report.log(s"boxing an unbox: {tree.symbol} -> {arg.tpe}")
                            arg

        def unbox(tree: Tree, pt: Type)(using Context): Tree =
            trace(i"unboxing {tree.showSummary()}: {tree.tpe} as a {pt}"):
                match pt:
                case ErasedValueType(tycon, underlying):
                    def unboxedTree(t: Tree) =
                        adaptToType(t, tycon).select(valueClassUnbox(tycon.symbol.asClass)).appliedToNone

                    # Null unboxing needs to be treated separately since we cannot call a method on null.
                    # "Unboxing" null to underlying is equivalent to doing null.asInstanceOf[underlying]
                    # See tests/pos/valueclasses/nullAsInstanceOfVC.scala for cases where this might happen.
                    val tree1 =
                        if tree.tpe.isRef(defn.NullClass): adaptToType(tree, underlying)
                        else if not (tree.tpe <:< tycon):
                            assert(not (tree.tpe.typeSymbol.isPrimitiveValueClass))
                            val nullTree = nullLiteral
                            val unboxedNull = adaptToType(nullTree, underlying)
                            evalOnce(tree)(t => If(t.select(defn.Object_eq).appliedTo(nullTree), unboxedNull, unboxedTree(t)))
                        else: unboxedTree(tree)

                    cast(tree1, pt)
                case _:
                    val cls = pt.classSymbol
                    if (cls `eq` defn.UnitClass): constant(tree, unitLiteral)
                    else:
                        assert(cls `ne` defn.ArrayClass)
                        ref(unboxMethod(cls.asClass)).appliedTo(tree)

        def cast(tree: Tree, pt: Type)(using Context): Tree =
            """ Generate a synthetic cast operation from tree.tpe to pt.
                Does not do any boxing/unboxing (this is handled upstream).
                Casts from and to ErasedValueType are special, see the explanation
                in ExtensionMethods#transform.
            """
            trace(i"cast {tree.tpe.widen} --> {pt}", show = True):
                def wrap(tycon: TypeRef) = ref(u2evt(tycon.typeSymbol.asClass)).appliedTo(tree)
                def unwrap(tycon: TypeRef) = ref(evt2u(tycon.typeSymbol.asClass)).appliedTo(tree)
                assert(not pt.isInstanceOf[SingletonType], pt)
                if pt.isRef(defn.UnitClass): unbox(tree, pt)
                else:
                    match (tree.tpe.widen, pt):
                    # Convert primitive arrays into reference arrays, this path is only
                    # needed to handle repeated arguments, see
                    # `Definitions#FromJavaObjectSymbol` and `ElimRepeated#adaptToArray`.
                    case (JavaArrayType(treeElem), JavaArrayType(ptElem)) if treeElem.widen.isPrimitiveValueType and not ptElem.isPrimitiveValueType:
                        cast(ref(defn.ScalaRuntime_toObjectArray).appliedTo(tree), pt)
                    # When casting between two EVTs, we need to check which one underlies the other to determine
                    # whether u2evt or evt2u should be used.
                    case (ErasedValueType(tycon1, underlying1) as tp1, ErasedValueType(tycon2, underlying2) as tp2):
                        if (tp1 <:< underlying2):
                            # Cast EVT(tycon1, underlying1) to EVT(tycon2, EVT(tycon1, underlying1))
                            wrap(tycon2)
                        else:
                            assert(underlying1 <:< tp2, i"Non-sensical cast between unrelated types {tp1} and {tp2}")
                            # Cast EVT(tycon1, EVT(tycon2, underlying2)) to EVT(tycon2, underlying2)
                            unwrap(tycon1)
                    # When only one type is an EVT then we already know that the other one is the underlying
                    case (_, ErasedValueType(tycon2, _)): wrap(tycon2)
                    case (ErasedValueType(tycon1, _), _): unwrap(tycon1)
                    case _:
                        if (pt.isPrimitiveValueType): primitiveConversion(tree, pt.classSymbol) else: tree.asInstance(pt)

        def adaptToType(tree: Tree, pt: Type)(using Context): Tree =
            """ Adaptation of an expression `e` to an expected type `PT`, applying the following
                rewritings exhaustively as long as the type of `e` is not a subtype of `PT`.

                  e -> e()           if `e` appears not as the function part of an application
                  e -> box(e)        if `e` is of erased value type
                  e -> unbox(e, PT)  otherwise, if `PT` is an erased value type
                  e -> box(e)        if `e` is of primitive type and `PT` is not a primitive type
                  e -> unbox(e, PT)  if `PT` is a primitive type and `e` is not of primitive type
                  e -> cast(e, PT)   otherwise
            """
            match pt:
            case (_: FunProto) | AnyFunctionProto: tree
            case _:
                match tree.tpe.widen:
                case (mt: MethodType) if tree.isTerm:
                    assert(mt.paramInfos.isEmpty, i"bad adapt for {tree}: {mt}")
                    adaptToType(tree.appliedToNone, pt)
                case tpw:
                    if (pt.isInstanceOf[ProtoType] or tree.tpe <:< pt): tree
                    else if (tpw.isErasedValueType):
                        if (pt.isErasedValueType): tree.asInstance(pt) else: adaptToType(box(tree), pt)
                    else if (pt.isErasedValueType): adaptToType(unbox(tree, pt), pt)
                    else if (tpw.isPrimitiveValueType and not pt.isPrimitiveValueType): adaptToType(box(tree), pt)
                    else if (pt.isPrimitiveValueType and not tpw.isPrimitiveValueType): adaptToType(unbox(tree, pt), pt)
                    else: cast(tree, pt)
        end adaptToType

        def adaptClosure(tree: tpd.Closure)(using Context): Tree =
            " The following code:\n\n ```\n     val f: Function1[Int, Any] = x => ...\n ```\n\n results in the creation of a closure and an implementation method in the typer:\n\n ```\n     def \\$anonfun(x: Int): Any = ...\n     val f: Function1[Int, Any] = closure(\\$anonfun)\n ```\n\n Notice that `\\$anonfun` takes a primitive as argument, but the SAM (Single Abstract Method)\n of `Function1` after erasure is:\n\n ```\n     def apply(x: Object): Object\n ```\n\n which takes a reference as argument. Hence, some form of adaptation is\n required. The most reliable way to do this adaptation is to replace the\n closure implementation method by a bridge method that forwards to the\n original method with appropriate boxing/unboxing. For our example above,\n this would be:\n\n ```\n     def \\$anonfun$adapted(x: Object): Object = \\$anonfun(BoxesRunTime.unboxToInt(x))\n     val f: Function1 = closure(\\$anonfun\\$adapted)\n ```\n\n But in some situations we can avoid generating this bridge, either\n because the runtime can perform auto-adaptation, or because we can\n replace the closure functional interface by a specialized sub-interface,\n see comments in this method for details.\n\n See test cases lambda-*.scala and t8017/ for concrete examples."
            val Closure(env, meth, tpt) = tree
            assert(env.isEmpty, tree)
            # The type of the lambda expression
            val lambdaType = tree.tpe
            # The interface containing the SAM that this closure should implement
            val functionalInterface = tpt.tpe
            # A lack of an explicit functional interface means we're implementing a scala.FunctionN
            val isFunction = not functionalInterface.exists
            # The actual type of the implementation method
            val implType = meth.tpe.widen.asInstanceOf[MethodType]
            val implParamTypes = implType.paramInfos
            val implResultType = implType.resultType
            val implReturnsUnit = implResultType.classSymbol `eq` defn.UnitClass
            # The SAM that this closure should implement.
            # At this point it should be already guaranteed that there's only one method to implement
            val Seq(sam: MethodType) = (lambdaType.possibleSamMethods.map(_.info): @unchecked)
            val samParamTypes = sam.paramInfos
            val samResultType = sam.resultType
            # Check if bridging is needed using the common function from TypeErasure
            val (paramAdaptationNeeded, resultAdaptationNeeded) =
                additionalAdaptationNeeded(implParamTypes, implResultType, samParamTypes, samResultType)
            if paramAdaptationNeeded or resultAdaptationNeeded:
                # Instead of instantiating `scala.FunctionN`, see if we can instantiate
                # a specialized sub-interface where the SAM type matches the
                # implementation method type, thus avoiding the need for bridging.
                # This optimization is skipped when using Scala.js because its backend
                # does not support closures using custom functional interfaces.
                if isFunction and not ctx.settings.scalajs.value:
                    val arity = implParamTypes.length

                    val specializedFunctionalInterface =
                        if not implType.hasErasedParams and defn.isSpecializableFunctionSAM(implParamTypes, implResultType):
                            # Using these subclasses is critical to avoid boxing since their
                            # SAM is a specialized method `apply$mc*$sp` whose default
                            # implementation in FunctionN boxes.
                            tpnme.JFunctionPrefix(arity).specializedFunction(implResultType, implParamTypes)
                        else if not paramAdaptationNeeded and implReturnsUnit:
                            # Here, there is no actual boxing to avoid so we could get by
                            # without JProcedureN, but Unit-returning functions are very
                            # common so it seems worth it to not generate bridges for them.
                            tpnme.JProcedure(arity)
                        else: EmptyTypeName

                    if not specializedFunctionalInterface.isEmpty:
                        return cpy.Closure(tree)(tpt = TypeTree(requiredClass(specializedFunctionalInterface).typeRef))

                # Otherwise, generate a new closure implemented with a bridge.
                val bridgeType =
                    if paramAdaptationNeeded:
                        if resultAdaptationNeeded: sam else: implType.derivedLambdaType(paramInfos = samParamTypes)
                    else: implType.derivedLambdaType(resType = samResultType)

                val bridge =
                    newSymbol(
                        ctx.owner,
                        AdaptedClosureName(meth.symbol.name.asTermName),
                        Flags.Synthetic | Flags.Method | Flags.Bridge,
                        bridgeType
                    )

                Closure(bridge, bridgeParamss =>
                    inContext(ctx.withOwner(bridge)):
                        val List(bridgeParams) = bridgeParamss
                        assert(ctx.typer.isInstanceOf[Erasure.Typer])
                        val rhs = Apply(meth, bridgeParams.lazyZip(implParamTypes).map(ctx.typer.adapt(_, _)))
                        ctx.typer.adapt(rhs, bridgeType.resultType)
                , targetType = functionalInterface).withSpan(tree.span)
            else: tree
        end adaptClosure
    end Boxing

    class Typer(erasurePhase: DenotTransformer) extends typer.ReTyper, NoChecking:
        from Boxing import *

        def isErased(tree: Tree)(using Context): Boolean =
            val sym = tree.symbol
            match tree:
            case TypeApply(Select(qual, _), _) if sym == defn.Any_typeCast: isErased(qual)
            case _: sym.isEffectivelyErased

        private def checkNotErased(tree: Tree)(using Context): {tree} =
            """ Check that
                  - erased values are not referred to from normal code
                  - inline method applications were inlined
                  - Java statics and packages can only be used in selections.
            """
            if not ctx.mode.`is`(Mode.Type):
                if isErased(tree):
                    val msg =
                        if tree.symbol.`is`(Flags.Inline):
                            em"{tree.symbol} is declared as `inline`, but was not inlined\n                  |\n                  |Try increasing `-Xmax-inlines` above {ctx.settings.XmaxInlines.value}"
                        else: em"{tree.symbol} is declared as `erased`, but is in fact used"

                    report.error(msg, tree.srcPos)
                match tree.symbol.getAnnotation(defn.CompileTimeOnlyAnnot):
                case Some(annot):
                    val message =
                        match annot.argumentConstantString(0):
                        case Some(msg):
                            val addendum =
                                match tree:
                                case (tree: RefTree) if tree.symbol == defn.Compiletime_deferred and tree.name != nme.deferred:
                                    i".\nNote that `deferred` can only be used under its own name when implementing a given in a trait; `{tree.name}` is not accepted."
                                case _: ""

                            (msg + addendum).toMessage
                        case _:
                            em"Reference to {tree.symbol.showLocated} should not have survived,\n                    |it should have been processed and eliminated during expansion of an enclosing macro or term erasure."

                    report.error(message, tree.srcPos)
                case _: ()  # OK
            tree
        end checkNotErased

        def checkPureErased(tree: untpd.Tree, isArgument: Boolean, isImplicit: Boolean = False)(using Context): Unit =
            """ Check that initializers of erased vals and arguments to erased parameters
                are pure expressions.
            """
            val tree1 = tree.asInstanceOf[tpd.Tree]
            inContext(preErasureCtx):
                if not tpd.isPureExpr(tree1):
                    report.error(ErasedNotPure(tree1, isArgument, isImplicit), tree1.srcPos)

        def erasedDef(sym: Symbol)(using Context): Tree =
            if sym.isClass:
                # We cannot simply drop erased classes, since then they would not generate classfiles
                # and would not be visible under separate compilation. So we transform them to
                # empty interfaces instead.
                tpd.ClassDef(sym.asClass, DefDef(sym.primaryConstructor.asTerm), Nil)
            else:
                if sym.owner.isClass: sym.dropAfter(erasurePhase)
                tpd.EmptyTree

        def erasedType(tree: untpd.Tree)(using Context): Type =
            val tp = tree.typeOpt
            if (tree.isTerm): erasedRef(tp) else: valueErasure(tp)

        override def promote(tree: untpd.Tree)(using Context): tree.ThisTree[Type] =
            assert(tree.hasType)
            val erasedTp = erasedType(tree)
            report.log(s"promoting {tree.show}: {erasedTp.showWithUnderlying()}")
            tree.withType(erasedTp)

        override def typedTypeTree(tree: untpd.TypeTree, pt: Type)(using Context): TypeTree =
            tree.withType(erasure(tree.typeOpt))
        """ When erasing most TypeTrees we should not semi-erase value types.
            This is not the case for `DefDef#tpt`, `ValDef#tpt` and `Typed#tpt`, they
            are handled separately by [[typedDefDef]], [[typedValDef]] and [[typedTyped]].
        """

        override def typedTyped(tree: untpd.Typed, pt: Type)(using Context): Tree =
            """ This override is only needed to semi-erase type ascriptions"""
            val Typed(expr, tpt) = tree
            if tpt.typeOpt.typeSymbol == defn.UnitClass: typed(expr, defn.UnitType)
            else:
                val tpt1 =
                    match tpt:
                    case Block(_, tpt): tpt  # erase type aliases (statements) from type block
                    case tpt: tpt

                val tpt2 = typedType(tpt1)
                val expr1 = typed(expr, tpt2.tpe)
                assignType(untpd.cpy.Typed(tree)(expr1, tpt2), tpt2)

        override def typedLiteral(tree: untpd.Literal)(using Context): Tree =
            if (tree.typeOpt.isRef(defn.UnitClass)): tree.withType(tree.typeOpt)
            else if (tree.const.tag == Constants.ClazzTag): clsOf(tree.const.typeValue)
            else: super.typedLiteral(tree)

        override def typedIdent(tree: untpd.Ident, pt: Type)(using Context): Tree =
            checkNotErased(super.typedIdent(tree, pt))

        override def typedSelect(tree: untpd.Select, pt: Type)(using Context): Tree =
            """ Type check select nodes, applying the following rewritings exhaustively
                on selections `e.m`, where `OT` is the type of the owner of `m` and `ET`
                is the erased type of the selection's original qualifier expression.

                    e.m1 -> e.m2          if `m1` is a member of a class that erases to Object and `m2` is
                                          the same-named member in Object.
                    e.m -> box(e).m       if `e` is primitive and `m` is a member or a reference class
                                          or `e` has an erased value class type.
                    e.m -> unbox(e).m     if `e` is not primitive and `m` is a member of a primtive type.
                    e.m -> cast(e, OT).m  if the type of `e` does not conform to OT and `m`
                                          is not an array operation.

                If `m` is an array operation, i.e. one of the members apply, update, length, clone, and
                <init> of class Array, we additionally try the following rewritings:

                    e.m -> runtime.array_m(e)   if ET is Object
                    e.m -> cast(e, ET).m        if the type of `e` does not conform to ET
                    e.clone -> e.clone'         where clone' is Object's clone method
                    e.m -> e.[]m                if `m` is an array operation other than `clone`.
            """
            if tree.name == nme.apply and integrateSelect(tree): return typed(tree.qualifier, pt)
            var qual1 := typed(tree.qualifier, AnySelectionProto)
            def qual1Type = qual1.tpe.widenDealias

            def mapOwner(sym: Symbol): Symbol =
                if not sym.exists and tree.name == nme.apply:
                    # PolyFunction apply Selects will not have a symbol, so deduce the owner
                    # from the typed tree of the erasure of the original qualifier's PolyFunction type.
                    # We cannot simply call `erasure` on the qualifier because its erasure might be
                    # `Object` due to how we erase intersections (see pos/i13950.scala).
                    # Instead, we manually lookup the type of `apply` in the qualifier.
                    inContext(preErasureCtx):
                        val qualTp = tree.qualifier.typeOpt.widen
                        if qualTp.derivesFrom(defn.PolyFunctionClass):
                            erasePolyFunction(qualTp.select(nme.apply).widen).classSymbol
                        else: NoSymbol
                else:
                    val owner = sym.maybeOwner
                    if defn.specialErasure.contains(owner):
                        assert(sym.isConstructor, s"{sym.showLocated}")
                        defn.specialErasure(owner)
                    else if defn.isSyntheticFunctionClass(owner): defn.functionTypeErasure(owner).typeSymbol
                    else: owner

            val origSym = tree.symbol
            if not origSym.exists and qual1Type.isInstanceOf[JavaArrayType]: return tree.asInstanceOf[Tree]  # we are re-typing a primitive array op
            val owner = mapOwner(origSym)

            val sym =
                (if (owner `eq` origSym.maybeOwner): origSym else: owner.info.decl(tree.name).symbol).orElse:
                    # We fail the sym.exists test for pos/i15158.scala, where we pass an infinitely
                    # recurring match type to an overloaded constructor. An equivalent test
                    # with regular apply methods succeeds. It's at present unclear whether
                    #  - the program should be rejected, or
                    #  - there is another fix.
                    # Therefore, we apply the fix to use the pre-erasure symbol, but only
                    # for constructors, in order not to mask other possible bugs that would
                    # trigger the assert(sym.exists, ...) below.
                    val prevSym = tree.symbol(using preErasureCtx)
                    if prevSym.isConstructor: prevSym else: NoSymbol

            assert(sym.exists, i"no owner from {owner}/{origSym.showLocated} in {tree}")
            if owner == defn.ObjectClass: qual1 := checkValue(qual1)

            def select(qual: Tree, sym: Symbol): Tree =
                untpd.cpy.Select(tree)(qual, sym.name).withType(NamedType(qual.tpe, sym))

            def selectArrayMember(qual: Tree, erasedPre: Type): Tree =
                if erasedPre.isAnyRef:
                    partialApply(ref(defn.runtimeMethodRef(tree.name.genericArrayOp)), qual :: Nil)
                else if not (qual.tpe <:< erasedPre): selectArrayMember(cast(qual, erasedPre), erasedPre)
                else: assignType(untpd.cpy.Select(tree)(qual, tree.name.primitiveArrayOp), qual)

            def adaptIfSuper(qual: Tree): Tree =
                match qual:
                case Super(thisQual, untpd.EmptyTypeIdent) if sym.owner.`is`(Flags.Trait):
                    val SuperType(thisType, _) = (qual.tpe: @unchecked)
                    cpy.Super(qual)(thisQual, untpd.Ident(sym.owner.asClass.name)).withType:
                        SuperType(thisType, sym.owner.typeRef)
                case _: qual

            def isJvmAccessible(cls: Symbol): Boolean =
                # Scala classes are always emitted as public, unless the
                # `private` modifier is used, but a non-private class can never
                # extend a private class, so such a class will never be a cast target.
                not cls.`is`(Flags.JavaDefined) or cls.isAccessibleFrom(cls.owner.thisType)(using preErasureCtx)
            """ Can we safely use `cls` as a qualifier without getting a runtime error on
                the JVM due to its accessibility checks?
            """

            @tailrec def recur(qual: Tree): Tree =
                val qualIsPrimitive = qual.tpe.widen.isPrimitiveValueType
                val symIsPrimitive = sym.owner.isPrimitiveValueClass

                def originalQual: Type =
                    erasure(inContext(preErasureCtx)(tree.qualifier.typeOpt.widen.finalResultType))

                def hasImmediateInlineParent: Boolean =
                    owner.isInlineTrait and (qual1Type.classSymbol `ne` sym.owner)
                    and qual1Type.classSymbol.info.parents.exists(_.classSymbol `eq` sym.owner)

                if qualIsPrimitive and not symIsPrimitive or qual.tpe.widenDealias.isErasedValueType:
                    recur(box(qual))
                else if not qualIsPrimitive and symIsPrimitive: recur(unbox(qual, sym.owner.typeRef))
                else if sym.owner `eq` defn.ArrayClass: selectArrayMember(qual, originalQual)
                else:
                    match adaptIfSuper(qual):
                    case (qual1: Super): select(qual1, sym)
                    case qual1 if hasImmediateInlineParent:
                        # If A is an inline trait and A.foo was inlined into B, references to b.foo (val b = B()) will still
                        # point to A.foo until now. We want them to point to B.foo so we get the benefit of specialization.
                        # We fix that here rather than in a separate phase because
                        # it needs to happen coordinated with erasure of Specialized traits, so that:
                        #    a) we see the erased A$sp$Int traits and can point at their members
                        #    b) we make the replacement before boxing in case A.foo is typed with T and B.foo specializes this to e.g. Int
                        #       Otherwise we will end up with Int.unbox(B.foo) instead of directly B.foo which won't typecheck.
                        val specializedInterfaceSym = qual1Type.classSymbol.asClass
                        val newSym = inContext(preErasureCtx)(sym.overridingSymbol(specializedInterfaceSym))
                        qual1.select(newSym)
                    case qual1 if sym.owner.isJavaStaticsClass and qual1.tpe.typeSymbol.isJavaStaticsClass:
                        # a Java static, possibly inherited by the qualifier, needs no receiver
                        select(qual1, sym)
                    case qual1 if not isJvmAccessible(qual1.tpe.typeSymbol) or not qual1.tpe.derivesFrom(sym.owner):
                        val castTarget =
                            #[ Avoid inaccessible cast targets, see i8661 ]# if isJvmAccessible(sym.owner) and sym.owner.isType: sym.owner.typeRef
                            else:
                                # If the owner is inaccessible, try going through the qualifier,
                                # but be careful to not go in an infinite loop in case that doesn't
                                # work either.
                                val tp = originalQual
                                if tp =:= qual1Type:
                                    return:
                                        errorTree(
                                            qual1,
                                            em"Unable to emit reference to {sym.showLocated}, {sym.owner} is not accessible in {ctx.owner.enclosingClass}"
                                        )
                                tp

                        recur(cast(qual1, castTarget))
                    case qual1: select(qual1, sym)
            end recur

            checkNotErased(recur(qual1))

        override def typedThis(tree: untpd.This)(using Context): Tree =
            if (tree.symbol == ctx.owner.lexicallyEnclosingClass or tree.symbol.isStaticOwner): promote(tree)
            else:
                report.log:
                    i"computing outer path from {ctx.owner.ownersIterator.toList}%, % to {tree.symbol}, encl class = {ctx.owner.enclosingClass}"
                outer.path(toCls = tree.symbol)

        override def typedTypeApply(tree: untpd.TypeApply, pt: Type)(using Context): Tree =
            val ntree =
                atPhase(erasurePhase):
                    # Use erased-type semantic to intercept TypeApply in explicit nulls
                    val interceptCtx = if ctx.explicitNulls: ctx.retractMode(Mode.SafeNulls) else: ctx
                    interceptTypeApply(tree.asInstanceOf[TypeApply])(using interceptCtx)
                .withSpan(tree.span)

            match ntree:
            case TypeApply(fun: Select, _) if not fun.symbol.exists and inContext(preErasureCtx)(fun.qualifier.tpe.widen.derivesFrom(defn.PolyFunctionClass)):
                # A type application `f[T_1, ..., T_M]` of a polymorphic function with a function
                # result erases to `f` itself. This is OK since any actual implementation of `f`
                # will have to immediately follow the type parameters with a value parameter list
                # (because of the restriction in Parsers that polymorphic function literals must
                # have value parameters). So no side effects are possible between type and value
                # parameters and we can simply wait until the first value parameter is passed.
                typed(fun.qualifier, pt)
            case TypeApply(fun, args):
                val fun1 = typedExpr(fun, AnyFunctionProto)
                match fun1.tpe.widen:
                case (funTpe: PolyType):
                    val args1 = args.mapconserve(typedType(_))
                    untpd.cpy.TypeApply(tree)(fun1, args1).withType(funTpe.instantiate(args1.tpes))
                case _: fun1
            case _: typedExpr(ntree, pt)

        override def typedBlock(tree: untpd.Block, pt: Type)(using Context): Tree =
            " Erase anonymous instances of specialized traits to \\$impl\\$ classes.\n Erase polymorphic closure literals to the erasure of their bodies."
            match tree.asInstanceOf[Block]:
            case AnonymousClassInstance(anon):
                match:
                    inContext(preErasureCtx):
                        Specialization.unapply(anon.typeTree.tpe, anon.typeTree.span).flatMap: spec =>
                            match anon.parentCalls:
                            case (obj :: parentsOfSpecTrait) if (spec.isSpecialized or spec.isFullySpecializedToTopClassesOrNothing) and (obj.symbol.owner == ctx.definitions.ObjectClass) and (parentsOfSpecTrait.forall(x => spec.symbol.asClass.baseClasses.exists(p => p == x.symbol.owner))):
                                val app: Tree = parentsOfSpecTrait.find(p => p.symbol.owner == spec.symbol).get
                                assert(app.isInstanceOf[Apply])  # At the very least we pass the Specialized instance.
                                val targetImplName = spec.newImplementationClassName
                                val implClass = spec.symbol.enclosingPackageClass.info.decls.lookup(targetImplName)
                                assert(implClass.exists and implClass.isClass)

                                val erased =  # Skip the type params which are not needed
                                    inContext(ctx.withSource(anon.typeTree.source))(Typed(Select(New(ref(implClass)), anon.ctor).appliedToTypeTrees(spec.unspecializedTypeArgs.map(tpd.TypeTree(_))).appliedToArgss(tpd.allArgss(app).tail.nestedMap(_.changeNonLocalOwners(anon.symbol.owner))), anon.typeTree)).withSpan:
                                        anon.typeTree.span

                                Some(erased)
                            case _: `None`
                :
                case Some(erased): typedTyped(erased, anon.typeTree.tpe)
                case `None`: super.typedBlock(tree, pt)
            case Block((mdef: DefDef) :: Nil, closure: Closure) if inContext(preErasureCtx)(mdef.symbol.info.isInstanceOf[PolyType]):
                val closureDef(_) as rhs = mdef.rhs.runtimeChecked
                super.typed(rhs, pt).changeOwnerAfter(mdef.symbol, ctx.owner, erasurePhase)
            case _: super.typedBlock(tree, pt)

        override def typedBind(tree: untpd.Bind, pt: Type)(using Context): Bind =
            atPhase(erasurePhase)(checkBind(promote(tree)))
            super.typedBind(tree, pt)

        override def typedApply(tree: untpd.Apply, pt: Type)(using Context): Tree =
            """ Besides normal typing, this method does uncurrying and collects parameters
                to anonymous functions of arity > 22.
            """
            val Apply(fun, args) = tree
            val origFun = fun.asInstanceOf[tpd.Tree]
            val origFunType = origFun.tpe.widen(using preErasureCtx)
            val insideBridge = ctx.owner.ownersIterator.exists(_.`is`(Flags.Bridge))

            val ownArgs =
                match origFunType:
                case (mt: MethodType) if mt.hasErasedParams and not insideBridge:
                    args.lazyZip(mt.paramErasureStatuses).flatMap: (arg, isErased) =>
                        if isErased:
                            checkPureErased(arg, isArgument = True, isImplicit = mt.isImplicitMethod and arg.span.isSynthetic)
                            Nil
                        else: arg :: Nil
                case _: args

            val fun1 = typedExpr(fun, AnyFunctionProto)
            match fun1.tpe.widen:
            case (mt: MethodType):
                val (xmt, #[ A method type like `mt` but with bunched arguments expanded to individual ones ]# bunchArgs, #[ whether arguments are bunched ]# outers) =
                    #[ the outer reference parameter(s) ]# if fun1.isInstanceOf[Apply]: (mt, fun1.removeAttachment(BunchedArgs).isDefined, Nil)
                    else:
                        val xmt = expandedMethodType(mt, origFun)
                        (xmt, xmt `ne` mt, outer.args(origFun))
                val args0 = outers ::: ownArgs
                val args1 = args0.zipWithConserve(xmt.paramInfos)(typedExpr)

                def mkApply(finalFun: Tree, finalArgs: List[Tree]) =
                    val app = untpd.cpy.Apply(tree)(finalFun, finalArgs).withType(applyResultType(xmt, args1))
                    if bunchArgs: app.withAttachment(BunchedArgs, ()) else: app

                def app(fun1: Tree): Tree =
                    match fun1:
                    case Block(stats, expr): cpy.Block(fun1)(stats, app(expr))
                    case Apply(fun2, SeqLiteral(prevArgs, argTpt) :: _) if bunchArgs:
                        mkApply(fun2, JavaSeqLiteral(prevArgs ++ args1, argTpt) :: Nil)
                    case Apply(fun2, prevArgs): mkApply(fun2, prevArgs ++ args1)
                    case _ if bunchArgs: mkApply(fun1, JavaSeqLiteral(args1, TypeTree(defn.ObjectType)) :: Nil)
                    case _: mkApply(fun1, args1)

                app(fun1)
            case t:
                if ownArgs.isEmpty or t.isError: fun1
                else:
                    raise:
                        new MatchError(i"tree {tree} has unexpected type of function {fun}/{fun1}: {t}, was {origFunType}, args = {ownArgs}")
        end typedApply

        # The following four methods take as the proto-type the erasure of the pre-existing type,
        # if the original proto-type is not a value type.
        # This makes all branches be adapted to the correct type.
        override def typedSeqLiteral(tree: untpd.SeqLiteral, pt: Type)(using Context): SeqLiteral =
            super.typedSeqLiteral(tree, erasure(tree.typeOpt))

        # proto type of typed seq literal is original type;

        override def typedIf(tree: untpd.If, pt: Type)(using Context): Tree =
            super.typedIf(tree, adaptProto(tree, pt))

        override def typedMatch(tree: untpd.Match, pt: Type)(using Context): Tree =
            super.typedMatch(tree, adaptProto(tree, pt))

        override def typedTry(tree: untpd.Try, pt: Type)(using Context): Try =
            super.typedTry(tree, adaptProto(tree, pt))

        private def adaptProto(tree: untpd.Tree, pt: Type)(using Context) =
            if (pt.isValueType): pt
            else if (tree.typeOpt.derivesFrom(ctx.definitions.UnitClass)): tree.typeOpt
            else: valueErasure(tree.typeOpt)

        override def typedInlined(tree: untpd.Inlined, pt: Type)(using Context): Tree =
            match super.typedInlined(tree, pt):
            case (tree: Inlined): Inlines.dropInlined(tree)

        override def typedValDef(vdef: untpd.ValDef, sym: Symbol)(using Context): Tree =
            if sym.isEffectivelyErased:
                checkPureErased(vdef.rhs, isArgument = False)
                erasedDef(sym)
            else:
                trace(i"erasing {vdef}"):
                    super.typedValDef(
                        untpd.cpy.ValDef(vdef)(tpt = untpd.TypedSplice(TypeTree(sym.info).withSpan(vdef.tpt.span))),
                        sym
                    )

        override def typedAssign(tree: untpd.Assign, pt: Type)(using Context): Tree =
            """ Type check assignments, erasing those to erased variables."""
            val untpd.Assign(lhs, rhs) = tree
            if lhs.symbol.`is`(Flags.Erased):
                checkPureErased(rhs, isArgument = False)
                EmptyTree
            else: super.typedAssign(tree, pt)

        override def typedDefDef(ddef: untpd.DefDef, sym: Symbol)(using Context): Tree =
            """ Besides normal typing, this function also compacts anonymous functions
                with more than `MaxImplementedFunctionArity` parameters to use a single
                parameter of type `[]Object`.
            """
            if sym.isEffectivelyErased or sym.name.`is`(BodyRetainerName) or sym.name.toString.endsWith(IndirectBodyRetainerSuffix):
                erasedDef(sym)
            else:
                val restpe = if sym.isConstructor: defn.UnitType else: sym.info.resultType

                var vparams :=
                    outerParamDefs(sym) ::: ddef.paramss.collect:
                        case untpd.ValDefs(vparams): vparams
                    .flatten.filterConserve(not _.symbol.`is`(Flags.Erased))

                def skipContextClosures(rhs: Tree, crCount: Int)(using Context): Tree =
                    if crCount == 0: rhs
                    else:
                        match rhs:
                        case closureDef(meth):
                            val contextParams = meth.termParamss.head
                            for param in contextParams:
                                if not param.symbol.`is`(Flags.Erased):
                                    param.symbol.copySymDenotation(owner = sym).installAfter(erasurePhase)
                                    vparams := vparams :+ param
                            if crCount == 1: meth.rhs.changeOwnerAfter(meth.symbol, sym, erasurePhase)
                            else: skipContextClosures(meth.rhs, crCount - 1)
                        case (inlined: Inlined): skipContextClosures(Inlines.dropInlined(inlined), crCount)

                var rhs1 := skipContextClosures(ddef.rhs.asInstanceOf[Tree], contextResultCount(sym))
                if sym.isAnonymousFunction and vparams.length > MaxImplementedFunctionArity:
                    val bunchedParam = newSymbol(sym, nme.ALLARGS, Flags.TermParam, JavaArrayType(defn.ObjectType))
                    def selector(n: Int) = ref(bunchedParam).select(defn.Array_apply).appliedTo(Literal(Constant(n)))

                    val paramDefs =
                        vparams.zipWithIndex.map:
                            case (paramDef, idx): assignType(untpd.cpy.ValDef(paramDef)(rhs = selector(idx)), paramDef.symbol)

                    vparams := ValDef(bunchedParam) :: Nil
                    rhs1 := Block(paramDefs, rhs1)

                val ddef1 =
                    untpd.cpy.DefDef(ddef)(
                        paramss = vparams :: Nil,
                        tpt = untpd.TypedSplice(TypeTree(restpe).withSpan(ddef.tpt.span)),
                        rhs = rhs1
                    )

                super.typedDefDef(ddef1, sym)
        end typedDefDef

        private def outerParamDefs(constr: Symbol)(using Context): List[ValDef] =
            """ The outer parameter definition of a constructor if it needs one"""
            if constr.isConstructor and needsOuterParam(constr.owner.asClass):
                match constr.info:
                case MethodTpe(outerName :: _, outerType :: _, _):
                    val outerSym = newSymbol(constr, outerName, Flags.Param | Flags.SyntheticArtifact, outerType)
                    ValDef(outerSym) :: Nil
                case _:
                    # There's a possible race condition that a constructor was looked at
                    # after erasure before we had a chance to run ExplicitOuter on its class
                    # If furthermore the enclosing class does not always have constructors,
                    # but needs constructors in this particular case, we miss the constructor
                    # accessor that's produced with an `enteredAfter` in ExplicitOuter, so
                    # `tranformInfo` of the constructor in erasure yields a method type without
                    # an outer parameter. We fix this problem by adding the missing outer
                    # parameter here.
                    constr.copySymDenotation(info = outer.addParam(constr.owner.asClass, constr.info)).installAfter:
                        erasurePhase
                    outerParamDefs(constr)
            else: Nil

        private def addRetainedInlineBodies(stats: List[untpd.Tree])(using Context): List[untpd.Tree] =
            """ For all statements in stats: given a retained inline method and
                its retainedBody method such as

                   inline override def f(x: T) = body1
                   private def f$retainedBody(x: T) = body2

                return the runtime version of `f` as

                   override def f(x: T) = body2

                Here, the owner of body2 is changed to f and all references
                to parameters of f$retainedBody are changed to references of
                corresponding parameters in f.

                `f$retainedBody` is subsequently mapped to the empty tree in `typedDefDef`
                which is then dropped in `typedStats`.
            """
            lazy val retainerDef: Map[Symbol, DefDef] =
                stats.collect:
                    case (stat: DefDef @unchecked) if stat.symbol.name.`is`(BodyRetainerName):
                        val retainer = stat.symbol
                        val origName = retainer.name.asTermName.exclude(BodyRetainerName)

                        val targetName =
                            if retainer.hasAnnotation(defn.TargetNameAnnot):
                                retainer.targetName.unmangle(BodyRetainerName).exclude(BodyRetainerName)
                            else: origName

                        val inlineMeth =
                            atPhase(typerPhase):
                                retainer.owner.info.decl(origName).matchingDenotation(retainer.owner.thisType, stat.symbol.info, targetName).symbol

                        (inlineMeth, stat)
                .toMap

            stats.mapConserve:
                case (stat: DefDef @unchecked) if stat.symbol.isRetainedInlineMethod:
                    val rdef = retainerDef(stat.symbol)
                    val fromParams = untpd.allParamSyms(rdef)
                    val toParams = untpd.allParamSyms(stat)
                    assert(fromParams.hasSameLengthAs(toParams))

                    val mapBody =
                        TreeTypeMap(
                            oldOwners = rdef.symbol :: Nil,
                            newOwners = stat.symbol :: Nil,
                            substFrom = fromParams,
                            substTo = toParams
                        )

                    cpy.DefDef(stat)(rhs = mapBody.transform(rdef.rhs))
                case stat: stat

        override def typedClosure(tree: untpd.Closure, pt: Type)(using Context): Tree =
            val xxl = defn.isXXLFunctionClass(tree.typeOpt.typeSymbol)
            var implClosure := super.typedClosure(tree, pt).asInstanceOf[Closure]
            if (xxl): implClosure := cpy.Closure(implClosure)(tpt = TypeTree(defn.FunctionXXLClass.typeRef))
            adaptClosure(implClosure)

        override def typedTypeDef(tdef: untpd.TypeDef, sym: Symbol)(using Context): Tree = EmptyTree

        def typedSpecializedClassDef(cdef: untpd.TypeDef, cls: ClassSymbol)(using Context): TypeDef =
            # drop Foo[Int] leading to duplicate Foo$sp$Int
            val TypeDef(_, implInit: Template) = (cdef: @unchecked)
            # Match corresponding class info erasure in TypeErasure::apply ClassInfo case
            val oldParents = implInit.asInstanceOf[Template].parents
            val superCtxNoSpec = disallowSpecializedCtx(using ctx.superCallContext)

            val newParents =
                # {source: Bar, Foo both specialized traits} inline trait Bar$sp$Int extends Object, Bar, Foo$sp$Int
                if cls.isSpecializedTraitInterface:
                    val (obj :: originalTrait :: inheritedParents) = (oldParents: @unchecked)
                    obj :: typedType(originalTrait)(using superCtxNoSpec) :: inheritedParents
                else if cls.isSpecializedTraitImplementationClass and not cls.isRawSpecializedTraitImplementationClass:
                    # {source: Bar, Foo both specialized traits} class Bar$impl$Int extends Object, Bar$sp$Int, Bar(10)

                    val (objectParent :: traitSpParent :: originalTraitSpecializedParent :: Nil) =
                        (oldParents: @unchecked)

                    val newParent =
                        match originalTraitSpecializedParent:
                        case (_: untpd.Apply): typedExpr(originalTraitSpecializedParent)(using superCtxNoSpec)
                        case _: typedType(originalTraitSpecializedParent)(using superCtxNoSpec)

                    objectParent :: traitSpParent :: newParent :: Nil
                else:
                    inContext(preErasureCtx):
                        val extraSpTraits =
                            oldParents.filter(p => p.symbol.isPrimaryConstructor and p.symbol.owner.isSpecializedTrait).map: p =>
                                p.tpe.resultType

                        def isPrimaryConsOfSpecTrait(tree: tpd.Tree): Boolean =
                            tree.symbol.isPrimaryConstructor and tree.symbol.owner.isSpecializedTrait

                        # {source: class Bar extends Foo[Int](10) with Baz[Int](10)}
                        # class Bar extends Object, Foo(10), Bar(10), Foo$sp$Int, Bar$sp$Int
                        oldParents.map(tp => if isPrimaryConsOfSpecTrait(tp): typedExpr(tp)(using superCtxNoSpec) else: tp) ::: extraSpTraits.map(sym => TypeTree(sym))

            cpy.TypeDef(cdef.asInstanceOf[TypeDef])(rhs = cpy.Template(implInit.asInstanceOf[Template])(parents = newParents))

        override def typedClassDef(cdef: untpd.TypeDef, cls: ClassSymbol)(using Context): Tree =
            val cdef1 =
                if ctx.compilationUnit.hasSpecializations: typedSpecializedClassDef(cdef, cls) else: cdef

            val TypeDef(name, Template(constr, _, _self_, _) as impl) as typedTree =
                (super.typedClassDef(cdef1, cls): @unchecked)

            # In the case where a trait extends a class, we need to strip any non trait class from the signature
            # and accept the first one (see tests/run/mixins.scala)
            val newTraits =
                impl.parents.tail.filterConserve: tree =>
                    def isTraitConstructor =
                        match tree:
                        case Trees.Block(_, expr): #[ Specific management for trait constructors (see tests/pos/i9213.scala) ]# expr.symbol.isConstructor and expr.symbol.owner.`is`(Flags.Trait)
                        case _: tree.symbol.isConstructor and tree.symbol.owner.`is`(Flags.Trait)

                    tree.symbol.`is`(Flags.Trait) or isTraitConstructor

            val newParents =
                if impl.parents.tail `eq` newTraits: impl.parents else: impl.parents.head :: newTraits

            cpy.TypeDef(typedTree)(rhs = cpy.Template(impl)(parents = newParents))

        override def typedAnnotated(tree: untpd.Annotated, pt: Type)(using Context): Tree =
            typed(tree.arg, pt)

        override def typedStats(stats: List[untpd.Tree], exprOwner: Symbol)(using Context): (List[Tree], Context) =
            # discard Imports first, since Bridges will use tree's symbol
            val stats00 = stats.filter(not _.isInstanceOf[untpd.Import])

            val stats0 =
                addRetainedInlineBodies(implementIndirectlyOverriddenInlines(stats00))(using preErasureCtx)

            val stats1 =
                if (takesBridges(ctx.owner)): new Bridges(ctx.owner.asClass, erasurePhase).add(stats0) else: stats0

            val (stats2, finalCtx) = super.typedStats(stats1, exprOwner)
            (stats2.filterConserve(not _.isEmpty), finalCtx)

        private def implementIndirectlyOverriddenInlines(stats: List[untpd.Tree])(using Context): List[untpd.Tree] =
            """ For every stat that is a private `$indirectRetainedBody`-named helper, create the actual public,
                concrete override of the abstract member it corresponds to, splicing in the helper's
                already-fully-resolved body. Mirrors `addRetainedInlineBodies`, except the target method
                doesn't exist yet as a statement here and must be created, not just matched by name.

                The helper itself is subsequently mapped to the empty tree in `typedDefDef`, same as an
                ordinary `$retainedBody` retainer.
            """
            val newOverrides =
                stats.collect:
                    case (stat: DefDef) if stat.symbol.name.toString.endsWith(IndirectBodyRetainerSuffix):
                        val helperSym = stat.symbol
                        val cls = helperSym.owner.asClass
                        val origName = helperSym.name.toString.stripSuffix(IndirectBodyRetainerSuffix).toTermName

                        val sym =
                            cls.baseClasses.iterator.map(_.info.decl(origName).symbol).find(s => s.exists and s.`is`(Flags.Deferred)).getOrElse:
                                NoSymbol

                        if not sym.exists:
                            assert(False, i"illegal state - {stat} retainer doesn't have a corresponding method")
                        else:
                            val newSym =
                                helperSym.asTerm.copy(owner = cls, name = origName, flags = (helperSym.flags &~ Flags.Private) | Flags.Override | (sym.flags & Flags.Protected), info = sym.info.asSeenFrom(cls.thisType, sym.owner), privateWithin = sym.privateWithin, coord = cls.coord).asTerm.entered

                            Some:
                                DefDef(newSym, prefss =>
                                    val mapBody =
                                        TreeTypeMap(
                                            oldOwners = helperSym :: Nil,
                                            newOwners = newSym :: Nil,
                                            substFrom = untpd.allParamSyms(stat),
                                            substTo = prefss.flatten.map(_.symbol)
                                        )

                                    mapBody.transform(stat.rhs)
                                )
                .flatten

            stats ++ newOverrides

        override def typedImport(tree: untpd.Import)(using Context) = EmptyTree
        """ Finally drops all (language-) imports in erasure.
            Since some of the language imports change the subtyping,
            we cannot check the trees before erasure.
        """

        override def adapt(tree: Tree, pt: Type, locked: TypeVars)(using Context): Tree =
            trace(i"adapting {tree.showSummary()}: {tree.tpe} to {pt}", show = True):
                if ctx.phase != erasurePhase and ctx.phase != erasurePhase.next:
                    # this can happen when reading annotations loaded during erasure,
                    # since these are loaded at phase typer.
                    atPhase(erasurePhase.next)(adapt(tree, pt, locked))
                else if (tree.isEmpty): tree
                else if (ctx.mode `is` Mode.Pattern): tree
                else: adaptToType(tree, pt)
        # TODO: replace with assertion once pattern matcher is active

        override def simplify(tree: Tree, pt: Type, locked: TypeVars)(using Context): {tree} = tree
        #[ debug help
        override def typed(tree: untpd.Tree, pt: Type, locked: TypeVars)(using Context): Tree =
          trace(i"erasing $tree, pt = $pt", show = true):
            try
              super.typed(tree, pt, locked)
            catch case ex: AssertionError =>
              println(i"failure while erasing $tree with $pt")
              throw ex
        ]#

    private def takesBridges(sym: Symbol)(using Context): Boolean =
        sym.isClass and not sym.isOneOf(Flags.Trait | Flags.Package)
