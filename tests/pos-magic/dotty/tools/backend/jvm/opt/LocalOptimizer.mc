#[
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
]#

# package dotty.tools
# package backend.jvm
# package opt
from .BTypes import ArrayBType, BType, ClassBType, PrimitiveBType, RefBType
from scala.annotation import switch, tailrec
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from .org.objectweb.asm.Opcodes import *
from .org.objectweb.asm import Type
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.tree.analysis import Frame
from .dotty.tools.backend.jvm.BTypes import InternalName
from .dotty.tools.backend.jvm.analysis import *
from .dotty.tools.backend.jvm.analysis.NullnessAnalyzer import NotNullValue, NullValue, NullnessValue
from .dotty.tools.backend.jvm.analysis.TypeFlowAnalyzer import NonLubbingTypeFlowAnalyzer
from .BCodeUtils import *
from .OptimizerUtils import *

class LocalOptimizer(callGraph: CallGraph, inliner: Inliner, ts: OptimizerKnownBTypes, bTypesFromClassfile: BTypesFromClassfile, settings: OptimizerSettings):
    """Optimizations within a single method. Certain optimizations enable others, for example removing
       unreachable code can render a `try` block empty and enable removeEmptyExceptionHandlers. The
       latter in turn enables more unreachable code to be eliminated (the `catch` block), so there is
       a cyclic dependency. Optimizations that depend on each other are therefore executed in a loop
       until reaching a fixpoint.

       The optimizations marked UPSTREAM enable optimizations that were already executed, so they cause
       another iteration in the fixpoint loop.

       nullness optimizations: rewrite null-checking branches to GOTO if nullness is known
         + enables downstream
           - unreachable code (null / non-null branch becomes unreachable)
           - box-unbox elimination (may render an escaping consumer of a box unreachable)
           - stale stores (aload x is replaced by aconst_null if it's known null)
           - simplify jumps (replaces conditional jumps by goto, so may enable goto chains)

       unreachable code / DCE (removes instructions of basic blocks to which there is no branch)
         + enables downstream:
           - stale stores (loads may be eliminated, removing consumers of a store)
           - empty handlers (try blocks may become empty)
           - simplify jumps (goto l; [dead code]; l: ...) => remove goto
           - stale local variable descriptors
           - (not box-unbox, which is implemented using prod-cons, so it doesn't consider dead code)

         note that eliminating empty handlers and stale local variable descriptors is required for
         correctness, see the comment in the body of `methodOptimizations`.

       box-unbox elimination (eliminates box-unbox pairs within the same method)
         + enables UPSTREAM:
           - nullness optimizations (a box extraction operation (unknown nullness) may be rewritten to
             a read of a non-null local. example in doc comment of box-unbox implementation)
           - further box-unbox elimination (e.g. an Integer stored in a Tuple; eliminating the tuple may
             enable eliminating the Integer)
         + enables downstream:
           - copy propagation (new locals are introduced, may be aliases of existing)
           - stale stores (multi-value boxes where not all values are used)
           - redundant casts (`("a", "b")._1`: the generic `_1` method returns `Object`, a cast
             to String is added. The cast is redundant after eliminating the tuple.)
           - empty local variable descriptors (local variables that were holding the box may become unused)
          - push-pop (due to artifacts of eliminating runtime type tests on primitives)

       copy propagation (replaces LOAD n to the LOAD m for the smallest m that is an alias of n)
         + enables downstream:
           - stale stores (a stored value may not be loaded anymore)
           - store-load pairs (a load n may now be right after a store n)

       stale stores (replace STORE by POP), rewrites `ClassTag(x).newArray`, inlines `array_apply/update`
         + enables UPSTREAM:
           - nullness optimizations (newArray rewrite or inlining may turn things non-null)
         + enables downstream:
           - push-pop (the new pop may be the single consumer for an instruction)
           - redundant casts (because rewrites `newArray`, the array type gets more precise)

       redundant casts and rewrite some intrinsics: eliminates casts that are statically known to
       succeed (uses type propagation), rewrites instanceof checks, rewrites intrinsics.
         + enables UPSTREAM:
           - box-unbox elimination (a removed checkcast may be a box consumer)
           - copy propagation (a removed checkcast may turn an upcasted local variable into an alias)
         + enables downstream:
           - push-pop for closure allocation elimination (every indyLambda is followed by a checkcast,
             see scala/bug#9540)
           - redundant casts (changing an instanceof to true/false removes branches and can make types
             of other values more precise)

       push-pop (when a POP is the only consumer of a value, remove the POP and its producer)
         + enables UPSTREAM:
           - stale stores (if a LOAD is removed, a corresponding STORE may become stale)
           - box-unbox elimination (push-pop may eliminate a closure allocation, rendering a captured
             box non-escaping)
           - redundant casts (Int.unbox(x) is replaced by `x.asInstanceOf[Integer]; pop`)
           - nullness (`x.intValue` is replaced by `if (x == null) throw null`)
         + enables downstream:
           - store-load pairs (a variable may become non-live)
           - stale handlers (push-pop removes code)
           - simplify jumps (push-pop removes code)

       store-load pairs (remove `STORE x; LOAD x` if x is otherwise not used in the method)
         + enables downstream:
           - empty handlers (code is removes, a try block may become empty)
           - simplify jumps (code is removed, a goto may become redundant for example)
           - stale local variable descriptors

       empty handlers (removes exception handlers whose try block is empty)
         + enables UPSTREAM:
           - unreachable code (catch block becomes unreachable)
           - box-unbox (a box may be escape in an operation in a dead handler)
         + enables downstream:
           - simplify jumps

       simplify jumps (various, like `GOTO l; l: ...`, see doc comments of individual optimizations)
         + enables UPSTREAM
           - unreachable code (`GOTO a; a: GOTO b; b: ...`, the first jump is changed to `GOTO b`, the second becomes unreachable)
           - store-load pairs (a `GOTO l; l: ...` is removed between store and load)
           - push-pop (`IFNULL l; l: ...` is replaced by `POP`)


       The following cleanup optimizations don't enable any upstream optimizations, so they can be
       executed once at the end, when the above optimizations reach a fixpoint.


       empty local variable descriptors (removes unused variables from the local variable table)

       empty line numbers (eliminates line number nodes that describe no executable instructions)

       At this point, we used to filter out redundant label nodes (sequences of labels without any
       executable instructions in between). However, this operation is relatively expensive, and
       unnecessary: labels don't exist in the classfile, they are lowered to bytecode offsets, so
       redundant labels disappear by design.


       Note on a method's maxLocals / maxStack: the backend only uses those values for running
       Analyzers. The values can be conservative approximations: if an optimization removes code and
       the maximal stack size is now smaller, the larger maxStack value will still work fine for
       running an Analyzer (just that frames allocate more space than required). The correct max
       values written to the bytecode are re-computed during classfile serialization.
       To keep things simpler, we don't update the max values in every optimization:
         - we do it in `removeUnreachableCodeImpl`, because it's quite straightforward
         - maxLocals is updated in `compactLocalVariables`, which runs at the end of method optimizations


       Note on updating the call graph: whenever an optimization eliminates a callsite or a closure
       instantiation, we eliminate the corresponding entry from the call graph.
    """
    from .LocalOptImpls import *
    private val boxUnbox = new BoxUnbox(callGraph, ts)
    private val copyProp = new CopyProp(callGraph, inliner, ts, settings)

    def run(clazz: ClassNode): Boolean =
        """Remove unreachable instructions from all (non-abstract) methods and apply various other
           cleanups to the bytecode.

           @param clazz The class whose methods are optimized
           @return      `true` if unreachable code was eliminated in some method, `false` otherwise.
        """
        clazz.methods.asScala.foldLeft(False):
            case (changed, method): methodOptimizations(method, clazz.name) or changed

    private def methodOptimizations(method: MethodNode, ownerClassName: InternalName): Boolean =
        """Run method-level optimizations, see comment on class [[LocalOpt]].

           Returns `true` if the bytecode of `method` was changed.
        """
        if (method.instructions.size == 0): return False  # fast path for abstract methods
        # unreachable-code also removes unused local variable nodes and empty exception handlers.
        # This is required for correctness, for example:
        #
        #   def f = { return 0; try { 1 } catch { case _ => 2 } }
        #
        # The result after removeUnreachableCodeImpl:
        #
        #   TRYCATCHBLOCK L0 L1 L2 java/lang/Exception
        #   L4
        #     ICONST_0
        #     IRETURN
        #   L0
        #   L1
        #   L2
        #
        # If we don't eliminate the handler, the ClassWriter emits:
        #
        #   TRYCATCHBLOCK L0 L0 L0 java/lang/Exception
        #   L1
        #     ICONST_0
        #     IRETURN
        #   L0
        #
        # This triggers "ClassFormatError: Illegal exception table range in class file C". Similar
        # for local variables in dead blocks. Maybe that's a bug in the ASM framework.

        var currentTrace: String | Null := None

        doTrace =
            match settings.optTrace:
            case Some(v: String):
                prefix = if (v == "_"): "" else: v
                s"{ownerClassName}.{method.name}".startsWith(prefix)
            case _: False

        def traceIfChanged(optName: String): Unit =
            if (doTrace):
                after = LogUtils.textify(method)
                if (currentTrace != after):
                    println(s"after {optName} in {method.name}")
                    println(after)
                currentTrace := after

        # Bounds the producer/consumer analysis work for this method, across all rounds and optimizations.
        # Once exhausted, the optimizations that need that analysis are skipped (they report no change);
        # the analysis completes before an optimization rewrites the method, so nothing is left half-done.
        budget = AnalysisBudget(settings.optAnalysisBudget)
        def withinBudget[T](noChange: T)(optimization: => T): T = budget.run(method, noChange)(optimization)

        #[
         * Runs the optimizations that depend on each other in a loop until reaching a fixpoint. See
         * comment in class [[LocalOpt]].
         *
         * Returns a pair of booleans (codeChanged, requireEliminateUnusedLocals).
        ]#
        def removalRound(requestNullness: Boolean, requestDCE: Boolean, requestBoxUnbox: Boolean, requestCopyProp: Boolean, requestStaleStores: Boolean, requestRedundantCasts: Boolean, requestPushPop: Boolean, requestStoreLoad: Boolean, maxRecursion: Int = 10): (Boolean, Boolean) =
            if (maxRecursion == 0): return (False, False)
            traceIfChanged("beforeMethodOpt")
            # NULLNESS OPTIMIZATIONS
            runNullness = settings.optNullnessTracking and requestNullness
            nullnessOptChanged = runNullness and nullnessOptimizations(method, ownerClassName)
            traceIfChanged("nullness")

            # UNREACHABLE CODE
            # Both AliasingAnalyzer (used in copyProp) and ProdConsAnalyzer (used in eliminateStaleStores,
            # boxUnboxElimination) require not having unreachable instructions (null frames).
            runDCE =
                (settings.optUnreachableCode and (requestDCE or nullnessOptChanged)) or settings.optBoxUnbox
                or settings.optCopyPropagation

            codeRemoved =
                if (runDCE): LocalOptImpls.removeUnreachableCodeImpl(method, ownerClassName, callGraph) else: False

            traceIfChanged("dce")
            # BOX-UNBOX
            runBoxUnbox = settings.optBoxUnbox and (requestBoxUnbox or nullnessOptChanged)

            boxUnboxChanged =
                runBoxUnbox and withinBudget(False)(boxUnbox.boxUnboxElimination(method, ownerClassName, budget))

            traceIfChanged("boxUnbox")
            # COPY PROPAGATION
            runCopyProp = settings.optCopyPropagation and (requestCopyProp or boxUnboxChanged)
            copyPropChanged = runCopyProp and copyProp.copyPropagation(method, ownerClassName)
            traceIfChanged("copyProp")

            # STALE STORES
            runStaleStores =
                settings.optCopyPropagation
                and (requestStaleStores or nullnessOptChanged or codeRemoved or boxUnboxChanged or copyPropChanged)

            val (storesRemoved, intrinsicRewrittenByStaleStores, callInlinedByStaleStores) =
                if (not runStaleStores): (False, False, False)
                else:
                    withinBudget((False, False, False)):
                        copyProp.eliminateStaleStoresAndRewriteSomeIntrinsics(method, ownerClassName, budget)
            traceIfChanged("staleStores")

            # REDUNDANT CASTS
            runRedundantCasts =
                settings.optRedundantCasts
                and (requestRedundantCasts or boxUnboxChanged or intrinsicRewrittenByStaleStores or callInlinedByStaleStores)

            val (typeInsnChanged, intrinsicRewrittenByCasts) =
                if (not runRedundantCasts): (False, False)
                else: eliminateRedundantCastsAndRewriteSomeIntrinsics(method, ownerClassName)
            traceIfChanged("redundantCasts")
            # PUSH-POP
            runPushPop = settings.optCopyPropagation and (requestPushPop or storesRemoved or typeInsnChanged)
            val (pushPopRemoved, pushPopCastAdded, pushPopNullCheckAdded) =
                if (not runPushPop): (False, False, False)
                else: withinBudget((False, False, False))(copyProp.eliminatePushPop(method, ownerClassName, budget))
            traceIfChanged("pushPop")

            # STORE-LOAD PAIRS
            runStoreLoad =
                settings.optCopyPropagation
                and (requestStoreLoad or boxUnboxChanged or copyPropChanged or pushPopRemoved)

            storeLoadRemoved = runStoreLoad and copyProp.eliminateStoreLoad(method)
            traceIfChanged("storeLoadPairs")

            # STALE HANDLERS
            removeHandlersResult =
                if (runDCE): removeEmptyExceptionHandlers(method) else: RemoveHandlersResult.NoneRemoved

            traceIfChanged("staleHandlers")
            # SIMPLIFY JUMPS
            # almost all of the above optimizations enable simplifying more jumps, so we just run it in every iteration
            runSimplifyJumps = settings.optSimplifyJumps
            jumpsChanged = runSimplifyJumps and simplifyJumps(method)
            traceIfChanged("simplifyJumps")
            # See doc comment in the beginning of this file (optimizations marked UPSTREAM)
            runNullnessAgain = boxUnboxChanged or pushPopNullCheckAdded or callInlinedByStaleStores
            runDCEAgain = removeHandlersResult.liveHandlerRemoved or jumpsChanged

            runBoxUnboxAgain =
                boxUnboxChanged or typeInsnChanged or pushPopRemoved or removeHandlersResult.liveHandlerRemoved

            runCopyPropAgain = typeInsnChanged
            runStaleStoresAgain = pushPopRemoved
            runRedundantCastsAgain = typeInsnChanged or pushPopCastAdded
            runPushPopAgain = jumpsChanged
            runStoreLoadAgain = jumpsChanged

            runAgain =
                runNullnessAgain or runDCEAgain or runBoxUnboxAgain or runCopyPropAgain or runStaleStoresAgain or runRedundantCastsAgain or runPushPopAgain
                or runStoreLoadAgain

            downstreamRequireEliminateUnusedLocals =
                runAgain
                and removalRound(requestNullness = runNullnessAgain, requestDCE = runDCEAgain, requestBoxUnbox = runBoxUnboxAgain, requestCopyProp = runCopyPropAgain, requestStaleStores = runStaleStoresAgain, requestRedundantCasts = runRedundantCastsAgain, requestPushPop = runPushPopAgain, requestStoreLoad = runStoreLoadAgain, maxRecursion = maxRecursion - 1)._2

            requireEliminateUnusedLocals =
                downstreamRequireEliminateUnusedLocals or nullnessOptChanged or #[ nullness opt may eliminate stores / loads, rendering a local unused ]# codeRemoved or #[ see comment in method `methodOptimizations` ]# boxUnboxChanged or #[ box-unbox renders locals (holding boxes) unused ]# storesRemoved or storeLoadRemoved
                or removeHandlersResult.handlerRemoved

            codeChanged =
                nullnessOptChanged or codeRemoved or boxUnboxChanged or copyPropChanged or storesRemoved or intrinsicRewrittenByStaleStores or callInlinedByStaleStores or typeInsnChanged or intrinsicRewrittenByCasts or pushPopRemoved or storeLoadRemoved or removeHandlersResult.handlerRemoved
                or jumpsChanged

            (codeChanged, requireEliminateUnusedLocals)

        # we run DCE even if `isDceDone(method)`: the DCE here is more thorough than
        # `minimalRemoveUnreachableCode` that run before inlining.
        val (nullnessDceBoxesCastsCopypropPushpopOrJumpsChanged, requireEliminateUnusedLocals) =
            removalRound(
                requestNullness = True,
                requestDCE = True,
                requestBoxUnbox = True,
                requestCopyProp = True,
                requestStaleStores = True,
                requestRedundantCasts = True,
                requestPushPop = True,
                requestStoreLoad = True
            )
        if (settings.optUnreachableCode): OptimizerUtils.setDceDone(method)

        # (*) Removing stale local variable descriptors is required for correctness, see comment in `methodOptimizations`
        localsRemoved =  # also removes unused  # (*)
            if (settings.optCompactLocals): compactLocalVariables(method)
            else if (requireEliminateUnusedLocals): removeUnusedLocalVariableNodes(method)()
            else: False

        traceIfChanged("localVariables")
        # The asm.MethodWriter writes redundant line numbers 1:1 to the classfile, so we filter them out
        # Note that this traversal also cleans up `LABEL_REACHABLE_STATUS` flags that were added to Label's
        # `stats` fields during `removeUnreachableCodeImpl`
        lineNumbersRemoved = removeEmptyLineNumbers(method)
        traceIfChanged("lineNumbers")
        # assert that local variable annotations are empty (we don't emit them) - otherwise we'd have
        # to eliminate those covering an empty range, similar to removeUnusedLocalVariableNodes.
        def nullOrEmpty[T](l: java.util.List[T]) = l == None or l.isEmpty
        assert(nullOrEmpty(method.visibleLocalVariableAnnotations), method.visibleLocalVariableAnnotations)
        assert(
            nullOrEmpty(method.invisibleLocalVariableAnnotations),
            method.invisibleLocalVariableAnnotations
        )
        # clear the non-official "access" flags once we're done and no longer look at them
        # OptimizerUtils.clearMaxsComputed(method)
        OptimizerUtils.clearDceDone(method)
        nullnessDceBoxesCastsCopypropPushpopOrJumpsChanged or localsRemoved or lineNumbersRemoved

    private def nullnessOptimizations(method: MethodNode, ownerClassName: InternalName): Boolean =
        """Apply various optimizations based on nullness analysis information.
             - IFNULL / IFNONNULL are rewritten to GOTO if nullness is known
             - IF_ACMPEQ / IF_ACMPNE are rewritten to GOTO if the both references are known null, or if
               one is known null and the other known not-null
             - ALOAD is replaced by ACONST_NULL if the local is known to hold null
             - ASTORE of null is removed if the local is known to hold null
             - INSTANCEOF of null is replaced by `ICONST_0`
             - scala.runtime.BoxesRunTime.unboxToX(null) is rewritten to a zero-value load
        """
        Limits.sizeOKForNullness(method) and:
            nullnessAnalyzer =
                new NullnessAnalyzer(
                    method,
                    ownerClassName,
                    ts.isNonNullMethodInvocation,
                    settings.optAssumeModulesNonNull
                )

            # When running nullness optimizations the method may still have unreachable code. Analyzer
            # frames of unreachable instructions are `null`.
            def frameAt(insn: AbstractInsnNode): Option[Frame[NullnessValue]] =
                Option(nullnessAnalyzer.frameAt(insn))

            def nullness(insn: AbstractInsnNode, slot: Int): Option[NullnessValue] =
                frameAt(insn).map(_.getValue(slot))

            def isNull(insn: AbstractInsnNode, slot: Int) = nullness(insn, slot).contains(NullValue)
            # cannot change instructions while iterating, it gets the analysis out of synch (indexed by instructions)
            toReplace = mutable.Map.empty[AbstractInsnNode, List[AbstractInsnNode]]
            it = method.instructions.iterator
            while (it.hasNext):
                match it.next():
                case (vi: VarInsnNode) if isNull(vi, vi.`var`):
                    if (vi.getOpcode == ALOAD): toReplace(vi) := List(new InsnNode(ACONST_NULL))
                    else if (vi.getOpcode == ASTORE):
                        for frame in frameAt(vi):
                            if frame.peekStack(0) == NullValue: toReplace(vi) := List(getPop(1))
                case (ji: JumpInsnNode):
                    isIfNull = ji.getOpcode == IFNULL
                    isIfNonNull = ji.getOpcode == IFNONNULL
                    if (isIfNull or isIfNonNull):
                        for frame in frameAt(ji):
                            nullness = frame.peekStack(0)
                            taken = nullness == NullValue and isIfNull or nullness == NotNullValue and isIfNonNull
                            avoided = nullness == NotNullValue and isIfNull or nullness == NullValue and isIfNonNull
                            if (taken or avoided):
                                jump = if (taken): List(new JumpInsnNode(GOTO, ji.label)) else: Nil
                                toReplace(ji) := getPop(1) :: jump
                    else:
                        isIfEq = ji.getOpcode == IF_ACMPEQ
                        isIfNe = ji.getOpcode == IF_ACMPNE
                        if (isIfEq or isIfNe):
                            for frame in frameAt(ji):
                                aNullness = frame.peekStack(1)
                                bNullness = frame.peekStack(0)
                                eq = aNullness == NullValue and bNullness == NullValue

                                ne =
                                    aNullness == NullValue and bNullness == NotNullValue
                                    or aNullness == NotNullValue and bNullness == NullValue

                                taken = isIfEq and eq or isIfNe and ne
                                avoided = isIfEq and ne or isIfNe and eq
                                if (taken or avoided):
                                    jump = if (taken): List(new JumpInsnNode(GOTO, ji.label)) else: Nil
                                    toReplace(ji) := getPop(1) :: getPop(1) :: jump
                case (ti: TypeInsnNode):
                    if (ti.getOpcode == INSTANCEOF):
                        for frame in frameAt(ti):
                            if frame.peekStack(0) == NullValue: toReplace(ti) := List(getPop(1), new InsnNode(ICONST_0))
                # Explicitly check for `x.equals(null)` when x is known nonnull
                case (mi: MethodInsnNode):
                    if (ts.isScalaUnbox(mi)):
                        for frame in frameAt(mi):
                            if frame.peekStack(0) == NullValue:
                                toReplace(mi) := List(getPop(1), loadZeroForTypeSort(Type.getReturnType(mi.desc).getSort))
                    else if mi.owner == "java/lang/Object" and mi.name == "equals" and mi.desc == "(Ljava/lang/Object;)Z":
                        frameAt(mi).foreach: frame =>
                            thisNullness = frame.peekStack(1)
                            otherNullness = frame.peekStack(0)
                            if thisNullness == NotNullValue and otherNullness == NullValue:
                                toReplace(mi) := List(getPop(1), getPop(1), new InsnNode(ICONST_0))
                    else if mi.owner == "java/util/Objects" and mi.name == "equals" and mi.desc == "(Ljava/lang/Object;Ljava/lang/Object;)Z":
                        frameAt(mi).foreach: frame =>
                            # As well as `Objects.equals` (which in Scala can be `x == y`) with `(null, null)`, `(null, nonnull)`, and `(nonnull, null)`

                            thisNullness = frame.peekStack(1)
                            otherNullness = frame.peekStack(0)
                            if thisNullness == NullValue and otherNullness == NullValue:
                                toReplace(mi) := List(getPop(1), getPop(1), new InsnNode(ICONST_1))
                            else if (thisNullness == NullValue and otherNullness == NotNullValue) or (thisNullness == NotNullValue and otherNullness == NullValue):
                                toReplace(mi) := List(getPop(1), getPop(1), new InsnNode(ICONST_0))
                case _: ()

            # We don't need to worry about CallGraph.closureInstantiations, the removed instructions are not IndyLambdas
            def removeFromCallGraph(insn: AbstractInsnNode): Unit =
                match insn:
                case (mi: MethodInsnNode): callGraph.removeCallsite(mi, method)
                case _: ()

            for (oldOp, newOps) in toReplace:
                for newOp in newOps: method.instructions.insertBefore(oldOp, newOp)
                method.instructions.remove(oldOp)
                removeFromCallGraph(oldOp)
            changed = toReplace.nonEmpty
            changed

    # Check for an Array.getLength(x) call where x is statically known to be of array type
    private def isArrayGetLengthOnStaticallyKnownArray(mi: MethodInsnNode, typeAnalyzer: NonLubbingTypeFlowAnalyzer): Boolean =
        AnalysisUtils.isArrayGetLength(mi) and:
            f = typeAnalyzer.frameAt(mi)
            f.getValue(f.stackTop).getType.getSort == Type.ARRAY

    private def getClassOnStaticallyKnownPrimitiveArray(mi: MethodInsnNode, typeAnalyzer: NonLubbingTypeFlowAnalyzer): Type | Null =
        if (mi.name == "getClass" and mi.owner == "java/lang/Object" and mi.desc == "()Ljava/lang/Class;"):
            f = typeAnalyzer.frameAt(mi)
            tp = f.getValue(f.stackTop).getType
            if (tp.getSort == Type.ARRAY): if (tp.getElementType.getSort != Type.OBJECT): return tp
        None

    private def eliminateRedundantCastsAndRewriteSomeIntrinsics(method: MethodNode, owner: InternalName): (Boolean, Boolean) =
        """Eliminate `CHECKCAST` instructions that are statically known to succeed. This is safe if the
           tested object is null: `null.asInstanceOf` always succeeds.

           Replace `INSTANCEOF` instructions with `ICONST_0/1` if the result is statically known.

           Since this optimization runs a type analysis, we use it to rewrite some intrinsic method calls
             - `java.lang.reflect.Arrays.getLength(x)` when `x` is statically known to be an array:
               rewrite to `ARRAYLENGTH`
             - `x.getClass` when `x` is statically known to be a primitive array. Rewrite to `LDC`.

           The type of the tested object is determined using a NonLubbingTypeFlowAnalyzer. Note that this
           analysis collapses LUBs of non-equal references types to Object for simplicity. Example:
           given `B <: A <: Object`, the cast in `(if (...) new B else new A).asInstanceOf[A]` would not
           be eliminated.

           Note: to rewrite `INSTANCEOF` tests, we also run a nullness analyzer. We need to know nullness
           because `null.isInstanceOf` is always `false`.

           Returns two booleans (typeInsnChanged, intrinsicRewritten)
        """
        if (not Limits.sizeOKForNullness(method)): (False, False)
        else:
            def isSubType(aDescOrIntN: String, bDescOrIntN: String): Boolean =
                # Neither a nor b may be descriptors for primitive types. INSTANCEOF and CHECKCAST require
                #   - "objectref must be of type reference" and
                #   - "constant pool item must be a class, array, or interface type"
                # However we may get a mix of descriptors and internal names. The typeAnalyzer returns
                # descriptors (`Lfoo/C;`), the descriptor in a TypeInsn is an internal name (`foo/C`) or an
                # array descriptor.
                def sameClass(a: String, b: String) =
                    a == b or a.length - 2 == b.length and a(0) == c'L' and a.last == c';' and a.regionMatches(1, b, 0, b.length)
                    or b.length - 2 == a.length and b(0) == c'L' and b.last == c';' and b.regionMatches(1, a, 0, a.length)

                sameClass(aDescOrIntN, bDescOrIntN) or sameClass(bDescOrIntN, ClassBType.javaLangObjectInternalName) or:
                    aType = bTypesFromClassfile.bTypeForDescriptorOrInternalNameFromClassfile(aDescOrIntN)
                    bType = bTypesFromClassfile.bTypeForDescriptorOrInternalNameFromClassfile(bDescOrIntN)
                    # TODO instead of getOrElse, we should bubble the warning up...
                    aType.flatMap(a => bType.map(b => a.conformsTo(b))).getOrElse(False)

            # precondition: !isSubType(aDescOrIntN, bDescOrIntN)
            def isUnrelated(aDescOrIntN: String, bDescOrIntN: String): Boolean =
                @tailrec def impl(aTp: BType, bTp: BType): Boolean =
                    match (aTp, bTp):
                    case (aa: ArrayBType, ba: ArrayBType): impl(aa.elementType, ba.elementType)
                    case (act: ClassBType, bct: ClassBType):
                        noItf = not act.isInterface and not bct.isInterface
                        noItf and not bct.conformsTo(act)
                    case (_: PrimitiveBType, _: RefBType) | (_: RefBType, _: PrimitiveBType): True
                    case (_: PrimitiveBType, _: PrimitiveBType):
                        # note that this case happens for array element types. [S does not conform to [I.
                        aTp != bTp
                    case _: False

                aType = bTypesFromClassfile.bTypeForDescriptorOrInternalNameFromClassfile(aDescOrIntN)
                bType = bTypesFromClassfile.bTypeForDescriptorOrInternalNameFromClassfile(bDescOrIntN)
                # TODO instead of getOrElse, we should bubble the warning up...
                aType.flatMap(a => bType.map(b => impl(a, b))).getOrElse(False)

            typeAnalyzer = new NonLubbingTypeFlowAnalyzer(method, owner)

            nullnessAnalyzer =
                new NullnessAnalyzer(method, owner, ts.isNonNullMethodInvocation, settings.optAssumeModulesNonNull)

            # cannot remove instructions while iterating, it gets the analysis out of synch (indexed by instructions)
            toReplace = mutable.Map.empty[AbstractInsnNode, List[AbstractInsnNode]]
            it = method.instructions.iterator
            while (it.hasNext):
                match it.next():
                case (ti: TypeInsnNode):
                    opc = ti.getOpcode
                    if (opc == CHECKCAST or opc == INSTANCEOF):
                        lazy val valueNullness =
                            frame = nullnessAnalyzer.frameAt(ti)
                            frame.getValue(frame.stackTop)

                        if (opc == INSTANCEOF and valueNullness == NullValue):
                            toReplace(ti) := List(getPop(1), new InsnNode(ICONST_0))
                        else:
                            valueDesc =
                                typeAnalyzer.preciseAaloadTypeDesc:
                                    frame = typeAnalyzer.frameAt(ti)
                                    frame.getValue(frame.stackTop)

                            if valueDesc != "Lnull;":
                                if (isSubType(valueDesc, ti.desc)):
                                    if (opc == CHECKCAST): toReplace(ti) := Nil
                                    else if (valueNullness == NotNullValue): toReplace(ti) := List(getPop(1), new InsnNode(ICONST_1))
                                else if (opc == INSTANCEOF and isUnrelated(valueDesc, ti.desc)):
                                    # the two types are unrelated, so the instance check is known to fail
                                    toReplace(ti) := List(getPop(1), new InsnNode(ICONST_0))
                case (mi: MethodInsnNode):
                    # Rewrite some known method invocations
                    if (isArrayGetLengthOnStaticallyKnownArray(mi, typeAnalyzer)):
                        # Array.getLength(x) where x is known to be an array
                        toReplace(mi) := List(new InsnNode(ARRAYLENGTH))
                    else:
                        # x.getClass where x is statically known to be a primitive array
                        getClassTp = getClassOnStaticallyKnownPrimitiveArray(mi, typeAnalyzer)
                        if (getClassTp != None): toReplace(mi) := List(getPop(1), new LdcInsnNode(getClassTp))
                case _: ()
            var typeInsnChanged := False
            var intrinsicRewritten := False
            for (oldOp, newOp) in toReplace:
                match oldOp:
                case (_: TypeInsnNode): typeInsnChanged := True
                case (_: MethodInsnNode): intrinsicRewritten := True
                case _: ()
                for n in newOp: method.instructions.insertBefore(oldOp, n)
                method.instructions.remove(oldOp)
            (typeInsnChanged, intrinsicRewritten)
