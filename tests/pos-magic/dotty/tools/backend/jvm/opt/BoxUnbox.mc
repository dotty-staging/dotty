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
from scala.annotation import tailrec
from scala.collection import AbstractIterator
from scala.collection import mutable
from scala.jdk.CollectionConverters import *
from org.objectweb.asm.Opcodes import *
from org.objectweb.asm import Type
from org.objectweb.asm.tree import *
from dotty.tools.backend.jvm.BTypes import InternalName
from dotty.tools.backend.jvm.analysis import AnalysisBudget, AsmAnalyzer, ProdConsAnalyzer
from dotty.tools.backend.jvm.BCodeUtils import *
from dotty.tools.dotc.core.StdNames import nme
from OptimizerUtils import *

class BoxUnbox(callGraph: CallGraph, ts: OptimizerKnownBTypes):
    def boxUnboxElimination(method: MethodNode, owner: InternalName, budget: AnalysisBudget): Boolean =
        "Eliminate box-unbox pairs within `method`. Such appear commonly after closure elimination:\n\n  def t2 = {\n    val f = (b: Byte, i: Int) => i + b // no specialized variant for this function type\n    f(1, 2) // invokes the generic `apply`\n  }\n\nThe closure optimizer re-writes the `apply` call to `anonfun\\$adapted` method, which takes\nboxed arguments. After inlining this method, we get\n\n  def t2 = {\n    val a = boxByte(1)\n    val b = boxInteger(2)\n    val r = boxInteger(anonfun\\$(unboxByte(a), unboxInt(b)))\n    unboxInt(r)\n  }\n\nAll these box/unbox operations are eliminated here.\n\nImplementation: for every box operation, find all consumers of the boxed value, then all\nproducers of these consumers, repeat until reaching a fixpoint. If this results in a set of\nboxing and unboxing operations, the box can be eliminated.\n\nThere are two methods for eliminating boxes:\n  M1: If there is a single boxing operation, the boxed value(s) are stored into new local\n      variable(s) at the allocation site. Accesses to the boxed value are re-written to reads /\n      writes of these locals. Advantages:\n        - supports mutable boxes (IntRef and friends)\n        - supports eliminating unbox operations even if the box object needs to be created\n          because it escapes (see E4)\n          - works by keeping the unboxed value(s) in locals AND the box in its original form\n          - only for immutable boxes: modifications to the escaped box cannot be applied to\n            the local variable(s) holding the boxed value(s).\n      Restriction:\n        - does not work if there are multiple boxing operations (see E1)\n\n  M2: If there are multiple boxing operations, the boxing operations are simply eliminated,\n      leaving the unboxed value(s) on the stack. Store / load operations that previously\n      acted on the box are adapted to handle the boxed type(s). If the box contains multiple\n      values (or a size-2 value, which doesn't fit into locals that were used for the box),\n      new local slots are used for store / load operations. Restrictions:\n        - does not support re-writing writes to (mutable) boxes (see E2)\n        - does not support re-writing reads of boxes that also escape (see E3)\n\n\nE1: M1 only works if there's a single boxing operation.\n  def e1(b: Boolean) = {\n    val i: Integer = box(10) // 10 is stored into a new local, box operation and i removed\n    val j: Integer = box(20) // 20 is stored into a new local, box operation and j removed\n    val r = if (b) i else j  // loads and stores of the box are eliminated, r no longer exists\n    unbox(r)                 // cannot rewrite: we don't know which local to load\n  }\nNote: the example has no write and the box does not escape, so M2 works here.\n\nE2: mutable boxes with multiple boxing operations cannot be eliminated.\n  M1: see E1\n  M2: cannot replace an `IntRef` on the stack by an `Int` value on the stack, an Int on the\n      stack cannot be modified.\n\n  def e2(b: Boolean) = {\n    val r1 = new IntRef(0)\n    val r2 = new IntRef(1)\n    val modRef = if (b) r1 else r2\n    modRef.elem += 10               // M1: cannot rewrite: which local to write? same as E1.\n    (if (b) r1 else r2).elem += 10  // M2: cannot change an Int on the stack\n    (r1.elem, r2.elem)\n  }\n\n\nE3: escaping boxes with multiple boxing operations cannot be rewritten.\n  M1: see E1.\n  M2: at *, instead of an Integer, an Int is on the stack, but the escape method expects an\n      Integer. We cannot just create a box at this point: if there are multiple escapes (or\n      an escape is executed more than once), the difference could be observed (reference\n      equality).\n\n  def e3(b: Boolean) = {\n    val i: Integer = box(1)\n    val j: Integer = box(2)\n    escape(if (b) i else j)  // *\n    unbox(if (b) i else j)\n }\n\n\nE4: M1 supports rewriting unbox operations of immutable boxes that escape\n  def e4 = {\n    val i: Integer = box(10) // 10 is stored into a new local, loaded as argument for the box call\n    escape(i)                // not changed, still loads the local i holding the box\n    unbox(i)                 // rewritten to a pop (of the box) and a load of the local variable\n  }\n\n\nE4 seems to be a bit of a corner case, but it's necessary to unblock box eliminations with\nmutual dependencies. Example:\n\n  val ((a, b), c) = ((1, 2), 3)\n  a + b + c\n\ngenerates (after a few cleanups) the following (pseudo-bytecode, ignoring primitive boxing, specialization):\n\n  load 1, load 2, new Tuple2  // stack: Tuple2\n  load 3                      // stack: Tuple2; Int\n  val local1 = new Tuple2\n  val local2 = local1._1.asInstanceOf[Tuple2]\n  val c = local1._2.asInstanceOf[Int]\n  if (local2 == null) throw new MatchError(local1)\n  val a = local2._1\n  val b = local2._2\n  a + b + c\n\nIn order to eliminate the tuples, we first need to eliminate the outer tuple (stored in local1)\n  - single box operation, so we use M1\n  - there are three consumers of the outer tuple: `local1._1`, `local1._2` and\n    `new MatchError(local1)`. in the last one, the tuple escapes.\n  - note that the MatchError creation is dead code: local2 is never null. However, our nullness\n    analysis cannot identify this: it does not track nullness through tuple stores and loads.\n  - if we re-write the non-escaping consumers of the outer tuple, but keep the tuple allocation\n    and the escaping consumer, we get the following:\n\n  load 1, load 2\n  val newLocal1 = new Tuple2; load newLocal1  // stack: Tuple2\n  val newLocal2 = 3; load newLocal2           // stack: Tuple2; Int\n  val local1 = new Tuple2\n  val local2 = newLocal1\n  val c = newLocal2\n  if (local2 == null) throw new MatchError(local1)\n  val a = local2._1\n  val b = local2._2\n  a + b + c\n\nAt this point, the nullness analysis sees that `local2 == null` is false, dead code elimination\nremoves the `throw new MatchError(local1)`. After eliminating the allocation of the outer tuple,\nthe inner tuple (stored in newLocal1) can also be eliminated.\n\n\nSpecial case for tuples wrt specialization: a tuple getter may box or unbox the value stored\nin the tuple: calling `_1` on a `Tuple2\\$mcII\\$sp` boxes the primitive Int stored in the tuple.\nSimilarly, calling `_1\\$mcI\\$sp` on a non-specialized `Tuple2` unboxes the Integer in the tuple.\nWhen eliminating such getters, we have to introduce appropriate box / unbox calls.\n\n\nTODO: add new calls (box / unbox) to the call graph (not urgent)\nTODO: update the call graph because stack heights change (not urgent).\n  this may also affect other optimizations, we ignored the issue so far. check how stack\n  heights stored in the call graph are used.\nNote: these tasks are not urgent because the call graph is not currently used during / after\nmethod-local optimizations, only before to perform inlining and closure rewriting."
        Limits.sizeOKForSourceValue(method) and:
            val toInsertBefore = mutable.Map.empty[AbstractInsnNode, List[AbstractInsnNode]]
            val toReplace = mutable.Map.empty[AbstractInsnNode, List[AbstractInsnNode]]
            val toDelete = mutable.Set.empty[AbstractInsnNode]
            val knownHandled = mutable.Set.empty[AbstractInsnNode]
            val prodCons = budget.prodConsAnalyzer(method, owner)
            var nextLocal := MethodMax.maxLocals(method)

            def getLocal(size: Int) =
                val r = nextLocal
                nextLocal += size
                r

            var maxStackGrowth := 0

            #[ Method M1 for eliminating box-unbox pairs (see doc comment in the beginning of this file) ]#
            def replaceBoxOperationsSingleCreation(creation: BoxCreation, finalCons: Set[BoxConsumer], boxKind: BoxKind, keepBox: Boolean): Unit =
                #[
                 * If the box is eliminated, all copy operations (loads, stores, others) of the box need to
                 * be removed. This method returns all copy operations that should be removed.
                 *
                 * Returns `None` in case some exotic copy operation is found that cannot be removed
                 * (DUP2_X1 and friends - these are never emitted by scalac). In this case, the box cannot
                 * be eliminated.
                ]#
                def copyOpsToEliminate: Option[Set[AbstractInsnNode]] =
                    var elidableCopyOps := Set.empty[AbstractInsnNode]
                    var replaceOK := True
                    val copyOps = new CopyOpsIterator(Set(creation), finalCons, prodCons)
                    while (replaceOK and copyOps.hasNext):
                        match copyOps.next():
                        case (vi: VarInsnNode): elidableCopyOps += vi
                        case copyOp if copyOp.getOpcode == DUP: elidableCopyOps += copyOp
                        case _: replaceOK := False
                    if (replaceOK): Some(elidableCopyOps) else: `None`

                val canRewrite =
                    keepBox or:
                        match copyOpsToEliminate:
                        case Some(copyOps):
                            toDelete ++= copyOps
                            True
                        case _: False

                if (canRewrite):
                    val localSlots =
                        Vector.`from`[(Int, Type)](boxKind.boxedTypes.iterator.map(tp => (getLocal(tp.getSize), tp)))

                    # store boxed value(s) into localSlots
                    val storeOps =
                        localSlots.reverseIterator.map:
                            case (slot, tp): new VarInsnNode(tp.getOpcode(ISTORE), slot)
                        .toList

                    val storeInitialValues =
                        match creation.loadInitialValues:
                        case Some(ops): ops ::: storeOps
                        case `None`: storeOps

                    if (keepBox):
                        val loadOps =
                            List.`from`[VarInsnNode]:
                                localSlots.iterator.map:
                                    case (slot, tp): new VarInsnNode(tp.getOpcode(ILOAD), slot)

                        toInsertBefore(creation.valuesConsumer) := storeInitialValues ::: loadOps
                    else:
                        toReplace(creation.valuesConsumer) := storeInitialValues
                        toDelete ++= creation.allInsns - creation.valuesConsumer
                    # rewrite consumers
                    finalCons.foreach:
                        case (write: StaticSetterOrInstanceWrite):
                            assert(not keepBox, s"cannot eliminate box write if the box remains (and escapes): {write}")
                            val (slot, tp) = localSlots(boxKind.extractedValueIndex(write))
                            val storeOp = new VarInsnNode(tp.getOpcode(ISTORE), slot)
                            toReplace(write.consumer) := List(storeOp)
                        case (c: EscapingConsumer): assert(keepBox, s"found escaping consumer, but box is eliminated: {c}")
                        case Drop(insn): if (keepBox): toReplace(insn) := List(getPop(1)) else: toDelete += insn
                        case extraction:
                            val (slot, tp) = localSlots(boxKind.extractedValueIndex(extraction))

                            val loadOps =
                                new VarInsnNode(tp.getOpcode(ILOAD), slot) :: extraction.postExtractionAdaptationOps(tp)

                            if (keepBox): toReplace(extraction.consumer) := getPop(1) :: loadOps
                            else: toReplace(extraction.consumer) := loadOps
                            toDelete ++= extraction.allInsns - extraction.consumer

            #[ Method M2 for eliminating box-unbox pairs (see doc comment in the beginning of this file) ]#
            def replaceBoxOperationsMultipleCreations(allCreations: Set[BoxCreation], allConsumers: Set[BoxConsumer], boxKind: BoxKind): Unit =
                #[
                 * If a single-value size-1 box is eliminated, local variables slots holding the box are
                 * reused to hold the unboxed value. In case there's an entry for that local variable in the
                 * method's local variables table (debug info), adapt the type.
                 *
                 * If there are multiple entries for a local variable that's changing types, then all
                 * entries for that variable are deleted - it's not obvious how to find the correct entry.
                 * Note that scalac never re-uses local variable slots for non-overlapping locals. Also note
                 * that all locals that are newly created during the optimizer don't have an entry either.
                 *
                 * Finally, note that variables that become unused are removed later from the table by
                 * removeUnusedLocalVariableNodes in LocalOpt.
                 *
                 * Unlike modifications that affect the method's instructions (which uses toReplace etc.),
                 * we can directly modify the local variable table - it does not affect the frames of the
                 * ProdCons analysis.
                ]#
                def updateLocalVariableTypes(reTypedLocals: Map[Int, Type]): Unit =
                    lazy val localsByIndex = method.localVariables.asScala.groupBy(_.index)
                    for (index, tp) in reTypedLocals:
                        match localsByIndex.get(index).map(_.toList):
                        case Some(List(local)): local.desc := tp.getDescriptor
                        case Some(locals): locals `foreach` method.localVariables.remove
                        case _: ()

                #[ Remove box creations - leave the boxed value(s) on the stack instead. ]#
                def replaceCreationOps(): Unit =
                    for creation in allCreations:
                        match creation.loadInitialValues:
                        case `None`: toDelete ++= creation.allInsns
                        case Some(ops):
                            toReplace(creation.valuesConsumer) := ops
                            toDelete ++= creation.allInsns - creation.valuesConsumer

                #[
                 * Replace a value extraction operation. For a single-value box, the extraction operation can
                 * just be removed. An extraction from a multi-value box is replaced by POP operations for the
                 * non-used values, and an xSTORE / xLOAD for the extracted value. Example: tuple3._2 becomes
                 * POP; xSTORE n; POP; xLOAD n.
                ]#
                def replaceExtractionOps(): Unit =
                    if (boxKind.boxedTypes.lengthCompare(1) == 0):
                        # fast path for single-value boxes
                        allConsumers.foreach: extraction =>
                            match extraction.postExtractionAdaptationOps(boxKind.boxedTypes.head):
                            case Nil:
                                match extraction:
                                case Drop(_): toReplace(extraction.consumer) := boxKind.boxedTypes.map(t => getPop(t.getSize))
                                case _: toDelete ++= extraction.allInsns
                            case ops:
                                toReplace(extraction.consumer) := ops
                                toDelete ++= extraction.allInsns - extraction.consumer
                    else:
                        for extraction in allConsumers:
                            val replacementOps =
                                match extraction:
                                case Drop(_): boxKind.boxedTypes.reverseIterator.map(t => getPop(t.getSize)).toList
                                case _:
                                    val valueIndex = boxKind.extractedValueIndex(extraction)
                                    if (valueIndex == 0):
                                        val pops = boxKind.boxedTypes.tail.map(t => getPop(t.getSize))
                                        pops ::: extraction.postExtractionAdaptationOps(boxKind.boxedTypes.head)
                                    else:
                                        var loadOps: List[AbstractInsnNode] | Null := None

                                        val consumeStack =
                                            boxKind.boxedTypes.zipWithIndex.reverseIterator.map:
                                                case (tp, i):
                                                    if (i == valueIndex):
                                                        val resultSlot = getLocal(tp.getSize)
                                                        loadOps :=
                                                            new VarInsnNode(tp.getOpcode(ILOAD), resultSlot) :: extraction.postExtractionAdaptationOps(tp)
                                                        new VarInsnNode(tp.getOpcode(ISTORE), resultSlot)
                                                    else: getPop(tp.getSize)
                                            .to(List)

                                        consumeStack ::: loadOps.nn

                            toReplace(extraction.consumer) := replacementOps
                            toDelete ++= extraction.allInsns - extraction.consumer

                match checkCopyOpReplacements(allCreations, allConsumers, boxKind.boxedTypes, nextLocal, prodCons):
                case Some((replacements, nextCopyOpLocal, reTypedLocals)):
                    toReplace ++= replacements
                    updateLocalVariableTypes(reTypedLocals)
                    nextLocal := nextCopyOpLocal
                    replaceCreationOps()
                    replaceExtractionOps()
                    # Conservative (safe) value for stack growth. In every frame that initially has a multi-value
                    # box on the stack, the stack now contains all the individual values. So for every eliminated
                    # box, the maxStack may be up to N-1 slots larger.
                    maxStackGrowth += boxKind.boxedTypes.length - 1
                case `None`: ()

            val it = method.instructions.iterator
            while (it.hasNext):
                val insn = it.next()
                if (not knownHandled(insn)):
                    match BoxKind.valueCreationKind(insn, prodCons):
                    case Some((boxCreation, boxKind)):
                        match allCreationsConsumers(boxCreation, boxKind, prodCons):
                        case Some((allCreations, allConsumers)):
                            val (escapingConsumers, boxConsumers) = allConsumers.partition(_.isEscaping)
                            if (boxConsumers.nonEmpty):
                                for c in allCreations: knownHandled ++= c.allInsns
                                for e in allConsumers: knownHandled ++= e.allInsns
                                val hasEscaping = escapingConsumers.nonEmpty
                                val hasWrite = allConsumers.exists(_.isWrite)
                                if (not hasEscaping and not hasWrite):
                                    # M2 -- see doc comment in the beginning of this file
                                    # If both M1 and M2 can be applied, we prefer M2 because it doesn't introduce new locals.
                                    replaceBoxOperationsMultipleCreations(allCreations, allConsumers, boxKind)
                                else if (allCreations.size == 1 and (not hasEscaping or not boxKind.isMutable)):
                                    # M1 -- see doc comment in the beginning of this file
                                    replaceBoxOperationsSingleCreation(allCreations.head, allConsumers, boxKind, keepBox = hasEscaping)
                        case `None`: ()
                    case `None`: ()

            # We don't need to worry about CallGraph.closureInstantiations, the removed instructions are not IndyLambdas
            def removeFromCallGraph(insn: AbstractInsnNode): Unit =
                match insn:
                case (mi: MethodInsnNode): callGraph.removeCallsite(mi, method)
                case _: ()

            for (location, ops) in toInsertBefore:
                for op in ops: method.instructions.insertBefore(location, op)
            for (oldOp, newOps) in toReplace:
                for newOp in newOps: method.instructions.insertBefore(oldOp, newOp)
                method.instructions.remove(oldOp)
                removeFromCallGraph(oldOp)
            for op in toDelete:
                method.instructions.remove(op)
                removeFromCallGraph(op)
            method.maxLocals := nextLocal
            method.maxStack := MethodMax.maxStack(method) + maxStackGrowth
            val changed = toInsertBefore.nonEmpty or toReplace.nonEmpty or toDelete.nonEmpty
            changed

    private def allCreationsConsumers(initialCreation: BoxCreation, boxKind: BoxKind, prodCons: ProdConsAnalyzer): Option[(Set[BoxCreation], Set[BoxConsumer])] =
        """Given a box creations operation
             - find all ultimate consumers for the produced value. then:
               - for all consumed values, find all producer operations. check that all are box creations
                 - recurse until reaching a fixpoint

           Returns a set of box creations and a set of box consumers. Note that the box consumers may
           contain [[EscapingConsumer]]s, even if there are multiple box creation operations. The callee
           will handle this case (and not attempt to eliminate the box).
        """
        var creations := Set(initialCreation)
        var consumers := Set.empty[BoxConsumer]

        def addCreations(boxConsumer: BoxConsumer): Boolean =
            val newProds =
                boxConsumer.boxProducers(prodCons).filterNot(prod => creations.exists(_.producer == prod))

            newProds.forall: prod =>
                match boxKind.checkBoxCreation(prod, prodCons):
                case Some(boxCreation):
                    creations += boxCreation
                    addBoxConsumers(boxCreation)
                case _: False

        def addBoxConsumers(creation: BoxCreation): Boolean =
            val newCons =
                creation.boxConsumers(prodCons, ultimate = True).filterNot: cons =>
                    consumers.exists(_.consumer == cons)

            newCons.forall: cons =>
                match boxKind.checkBoxConsumer(cons, prodCons):
                case Some(boxConsumer):
                    consumers += boxConsumer
                    addCreations(boxConsumer)
                case _:
                    creations.size <= 1 and:
                        # If there's a single box creation, the box operations can still be rewritten
                        consumers += EscapingConsumer(cons)
                        True

        if (addBoxConsumers(initialCreation)): Some((creations, consumers)) else: `None`

    private def checkCopyOpReplacements(initialProds: Set[BoxCreation], finalCons: Set[BoxConsumer], valueTypes: List[Type], nextLocal: Int, prodCons: ProdConsAnalyzer): Option[(Map[AbstractInsnNode, List[AbstractInsnNode]], Int, Map[Int, Type])] =
        """Takes two sets `initialProds` and `finalCons` such that all boxes produced by the first set
           are only consumed by an operation in the second set.

           Returns a map that replaces copy operations (ALOAD / ASTORE) between the producers and
           consumers with corresponding copy operations for the values stored in the box. The returned
           `Int` value returns the next free local variable slot.

           Examples:
             - for an Integer box, an ASTORE x is simply replaced by ISTORE x
             - for a pair of two references, an ASTORE x is replaced by `ASTORE x1; ASTORE x2` where x1
               and x2 are fresh locals

           Not all copy operations can be supported: DUP only works for single-value boxes, the more
           exotic copy operations (DUP2_X2) are not supported (note that Scalac never emits them). If a
           copy operation cannot be replaced, this method returns `None`.
        """
        var replacements := Map.empty[AbstractInsnNode, List[AbstractInsnNode]]
        var reTypedLocals := Map.empty[Int, Type]
        var nextCopyOpLocal := nextLocal
        val newLocalsMap: mutable.LongMap[List[(Type, Int)]] = mutable.LongMap.empty

        def newLocals(index: Int) =
            newLocalsMap.getOrElseUpdate(index, match valueTypes:
                case List(t) if t.getSize == 1:
                    reTypedLocals += (index, t)
                    List((t, index))
                case _:
                    valueTypes.map: t =>
                        val newIndex = nextCopyOpLocal
                        nextCopyOpLocal += t.getSize
                        (t, newIndex)
            )

        var replaceOK := True
        val copyOps = new CopyOpsIterator(initialProds, finalCons, prodCons)
        while (replaceOK and copyOps.hasNext):
            match copyOps.next():
            case (vi: VarInsnNode):
                val isLoad = vi.getOpcode == ALOAD

                val typedVarOp =
                    (tp: (Type, Int)) =>
                        val opc = tp._1.getOpcode(if (isLoad): ILOAD else: ISTORE)
                        new VarInsnNode(opc, tp._2)

                val locs = newLocals(vi.`var`)
                replacements += (vi, (if (isLoad): locs.map(typedVarOp) else: locs.map(typedVarOp).reverse))
            case copyOp:
                if (copyOp.getOpcode == DUP and valueTypes.lengthCompare(1) == 0):
                    if (valueTypes.head.getSize == 2): replacements += (copyOp, List(new InsnNode(DUP2)))
                else: replaceOK := False
        if (replaceOK): Some((replacements, nextCopyOpLocal, reTypedLocals)) else: `None`

    private class CopyOpsIterator(initialCreations: Set[BoxCreation], finalCons: Set[BoxConsumer], prodCons: ProdConsAnalyzer) extends AbstractIterator[AbstractInsnNode]:
        """For a set of box creation operations and a corresponding set of box consumer operations,
           this iterator returns all copy operations (load, store, dup) that are in between.
        """
        private val queue =
            mutable.Queue.empty[AbstractInsnNode] ++= initialCreations.iterator.flatMap(_.boxConsumers(prodCons, ultimate = False))

        # a single copy operation can consume multiple producers: val a = if (b) box(1) else box(2).
        # the `ASTORE a` has two producers (the two box operations). we need to handle it only once.
        private val visited = mutable.Set.empty[AbstractInsnNode]
        private val boxConsumingOps = finalCons.map(_.consumer)

        @tailrec private def advanceToNextCopyOp(): Unit =
            if (queue.nonEmpty):
                val h = queue.front
                if (visited(h) or boxConsumingOps(h)):
                    queue.dequeue()
                    advanceToNextCopyOp()

        def hasNext: Boolean =
            advanceToNextCopyOp()
            queue.nonEmpty

        def next(): AbstractInsnNode =
            advanceToNextCopyOp()
            val r = queue.dequeue()
            visited += r
            queue ++= prodCons.consumersOfOutputsFrom(r)
            r

    private trait BoxKind:
        def checkBoxCreation(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxCreation]
        def checkBoxConsumer(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxConsumer]
        def boxedTypes: List[Type]
        def extractedValueIndex(extraction: BoxConsumer): Int
        def isMutable: Boolean

    private object BoxKind:
        def valueCreationKind(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[(BoxCreation, BoxKind)] =
            PrimitiveBox.checkPrimitiveBox(insn, `None`, prodCons) `orElse` Ref.checkRefCreation(insn, `None`, prodCons) `orElse` Tuple.checkTupleCreation(insn, `None`, prodCons)

        def checkInstanceCreation(newOp: TypeInsnNode, prodCons: ProdConsAnalyzer): Option[(InsnNode, MethodInsnNode)] =
            """Check if `newOp` is part of a standard object construction pattern in which:

                 NEW T
                 DUP
                 [load constructor args]
                 INVOKESPECIAL T.init

               The method ensures that the entire construction pattern is closed in itself, without any
               branches going in or out. This is checked by looking at producers / consumers:
                 - `DUP` is the only consumer of `NEW`, and vice versa
                 - `DUP` the only producer for the receiver of the constructor call
                 - The set of consumers of `DUP` without the constructor call is the same as
                   the set of consumers of the value on the stack top after the constructor call
            """
            val newCons = prodCons.consumersOfOutputsFrom(newOp)
            if (newCons.size == 1 and newCons.head.getOpcode == DUP):
                val dupOp = newCons.head.asInstanceOf[InsnNode]
                if (prodCons.producersForInputsOf(dupOp) == Set(newOp)):
                    val dupCons = prodCons.consumersOfOutputsFrom(dupOp)

                    val initCalls =
                        dupCons.collect:
                            case (mi: MethodInsnNode) if mi.name == BCodeUtils.INSTANCE_CONSTRUCTOR_NAME and mi.owner == newOp.desc:
                                mi

                    if (initCalls.size == 1):
                        val initCall = initCalls.head
                        val numArgs = Type.getArgumentTypes(initCall.desc).length

                        val receiverProds =
                            prodCons.producersForValueAt(initCall, prodCons.frameAt(initCall).stackTop - numArgs)

                        if (receiverProds == Set(dupOp)):
                            val dupConsWithoutInit = dupCons - initCall
                            val afterInit = initCall.getNext
                            val stackTopAfterInit = prodCons.frameAt(afterInit).stackTop
                            val initializedInstanceCons = prodCons.consumersOfValueAt(afterInit, stackTopAfterInit)
                            if (initializedInstanceCons == dupConsWithoutInit): return Some((dupOp, initCall))
            `None`

        def checkReceiverPredefLoad(mi: MethodInsnNode, prodCons: ProdConsAnalyzer): Option[AbstractInsnNode] =
            "If `mi` is an invocation of a method on Predef, check if the receiver is a GETSTATIC of\nPredef.MODULE\\$ and return it."
            val numArgs = Type.getArgumentTypes(mi.desc).length
            val receiverProds = prodCons.producersForValueAt(mi, prodCons.frameAt(mi).stackTop - numArgs)
            if (receiverProds.size == 1):
                val prod = receiverProds.head
                if (OptimizerUtils.isPredefLoad(prod) and prodCons.consumersOfOutputsFrom(prod) == Set(mi)):
                    return Some(prod)
            `None`

    private case class PrimitiveBox(boxedType: Type, boxClass: InternalName) extends BoxKind:
        from PrimitiveBox import *

        def checkBoxCreation(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxCreation] =
            checkPrimitiveBox(insn, Some(self), prodCons).map(_._1)

        def checkBoxConsumer(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxConsumer] =
            checkPrimitiveUnbox(insn, self, prodCons)

        def boxedTypes: List[Type] = List(boxedType)
        def extractedValueIndex(extraction: BoxConsumer): Int = 0
        def isMutable = False

    private object PrimitiveBox:
        private def boxedType(mi: MethodInsnNode) = Type.getArgumentTypes(mi.desc)(0)

        private def boxClass(mi: MethodInsnNode) =
            if (mi.name == BCodeUtils.INSTANCE_CONSTRUCTOR_NAME): mi.owner
            else: Type.getReturnType(mi.desc).getInternalName

        private val primBoxSupertypes: Map[InternalName, Set[InternalName]] =
            def transitiveSupertypes(clsbt: ClassBType): Set[ClassBType] =
                (clsbt.info.superClass ++ clsbt.info.interfaces).flatMap(transitiveSupertypes).toSet + clsbt

            ts.boxedClassOfPrimitive.values.map(bc => (bc.internalName, (transitiveSupertypes(bc).map(_.internalName) + bc.internalName))).toMap

        def checkPrimitiveBox(insn: AbstractInsnNode, expectedKind: Option[PrimitiveBox], prodCons: ProdConsAnalyzer): Option[(BoxCreation, PrimitiveBox)] =
            # mi is either a box factory or a box constructor invocation
            def checkKind(mi: MethodInsnNode) =
                match expectedKind:
                case Some(kind): if (kind.boxClass == boxClass(mi)): expectedKind else: `None`
                case `None`: Some(PrimitiveBox(boxedType(mi), boxClass(mi)))

            match insn:
            case (mi: MethodInsnNode):
                if (ts.isScalaBox(mi) or ts.isJavaBox(mi)):
                    checkKind(mi).map((StaticFactory(mi, loadInitialValues = `None`), _))
                else if (ts.isPredefAutoBox(mi)):
                    [(ModuleFactory(predefLoad, mi), kind) for predefLoad in BoxKind.checkReceiverPredefLoad(mi, prodCons) for kind in checkKind(mi)]
                else: `None`
            case (ti: TypeInsnNode) if ti.getOpcode == NEW and ts.primitiveBoxConstructors.contains(ti.desc):
                [(InstanceCreation(ti, dupOp, initCall), kind) for (dupOp, initCall) in BoxKind.checkInstanceCreation(ti, prodCons) if ts.isPrimitiveBoxConstructor(initCall) for kind in checkKind(initCall)]
            case _: `None`

        private def checkPrimitiveUnbox(insn: AbstractInsnNode, kind: PrimitiveBox, prodCons: ProdConsAnalyzer): Option[BoxConsumer] =
            def typeOK(mi: MethodInsnNode) = kind.boxedType == Type.getReturnType(mi.desc)
            match insn:
            case (mi: MethodInsnNode):
                if ((ts.isScalaUnbox(mi) or ts.isJavaUnbox(mi)) and typeOK(mi)):
                    Some(StaticGetterOrInstanceRead(mi))
                else if (ts.isPredefAutoUnbox(mi) and typeOK(mi)):
                    BoxKind.checkReceiverPredefLoad(mi, prodCons).map(ModuleGetter(_, mi))
                else: `None`
            case (ti: TypeInsnNode) if insn.getOpcode == INSTANCEOF:
                val success = primBoxSupertypes(kind.boxClass).contains(ti.desc)
                Some(BoxedPrimitiveTypeCheck(ti, success))
            case (i: InsnNode) if i.getOpcode == POP: Some(Drop(i))
            case _: `None`

    private case class Ref(boxedType: Type, refClass: InternalName) extends BoxKind:
        from Ref import *

        def checkBoxCreation(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxCreation] =
            checkRefCreation(insn, Some(self), prodCons).map(_._1)

        def checkBoxConsumer(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxConsumer] =
            checkRefConsumer(insn, self)

        def boxedTypes: List[Type] = List(boxedType)
        def extractedValueIndex(extraction: BoxConsumer): Int = 0
        def isMutable = True

    private object Ref:
        private def boxedType(mi: MethodInsnNode): Type = ts.runtimeRefClassBoxedType(mi.owner)
        private def refClass(mi: MethodInsnNode): InternalName = mi.owner

        private def loadZeroValue(refZeroCall: MethodInsnNode): List[AbstractInsnNode] =
            List(loadZeroForTypeSort(ts.runtimeRefClassBoxedType(refZeroCall.owner).getSort))

        private val refSupertypes = Set("java/io/Serializable", ClassBType.javaLangObjectInternalName)

        def checkRefCreation(insn: AbstractInsnNode, expectedKind: Option[Ref], prodCons: ProdConsAnalyzer): Option[(BoxCreation, Ref)] =
            def checkKind(mi: MethodInsnNode): Option[Ref] =
                match expectedKind:
                case Some(kind): if (kind.refClass == refClass(mi)): expectedKind else: `None`
                case `None`: Some(Ref(boxedType(mi), refClass(mi)))

            match insn:
            case (mi: MethodInsnNode):
                if (ts.isRefCreate(mi)): checkKind(mi).map((StaticFactory(mi, loadInitialValues = `None`), _))
                else if (ts.isRefZero(mi)):
                    checkKind(mi).map((StaticFactory(mi, loadInitialValues = Some(loadZeroValue(mi))), _))
                else: `None`
            case (ti: TypeInsnNode) if ti.getOpcode == NEW and ts.srRefConstructors.contains(ti.desc):
                [(InstanceCreation(ti, dupOp, initCall), kind) for (dupOp, initCall) in BoxKind.checkInstanceCreation(ti, prodCons) if ts.isRuntimeRefConstructor(initCall) for kind in checkKind(initCall)]
            case _: `None`

        private def checkRefConsumer(insn: AbstractInsnNode, kind: Ref): Option[BoxConsumer] =
            match insn:
            case (fi: FieldInsnNode) if fi.owner == kind.refClass and fi.name == "elem":
                if (fi.getOpcode == GETFIELD): Some(StaticGetterOrInstanceRead(fi))
                else if (fi.getOpcode == PUTFIELD): Some(StaticSetterOrInstanceWrite(fi))
                else: `None`
            case (ti: TypeInsnNode) if ti.getOpcode == INSTANCEOF:
                Some(BoxedPrimitiveTypeCheck(ti, ti.desc == kind.refClass or refSupertypes.contains(ti.desc)))
            case (i: InsnNode) if i.getOpcode == POP: Some(Drop(i))
            case _: `None`

    private case class Tuple(boxedTypes: List[Type], tupleClass: InternalName) extends BoxKind:
        from Tuple import *

        def checkBoxCreation(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxCreation] =
            checkTupleCreation(insn, Some(self), prodCons).map(_._1)

        def checkBoxConsumer(insn: AbstractInsnNode, prodCons: ProdConsAnalyzer): Option[BoxConsumer] =
            checkTupleExtraction(insn, self, prodCons)

        def extractedValueIndex(extraction: BoxConsumer): Int =
            match extraction:
            case StaticGetterOrInstanceRead(mi: MethodInsnNode): tupleGetterIndex(mi.name)
            case PrimitiveBoxingGetter(mi): tupleGetterIndex(mi.name)
            case PrimitiveUnboxingGetter(mi, _): tupleGetterIndex(mi.name)
            case _: raise new AssertionError(s"Expected tuple getter, found {extraction}")

        def isMutable = False

    private object Tuple:
        private def boxedTypes(mi: MethodInsnNode): List[Type] = Type.getArgumentTypes(mi.desc).toList

        private def tupleClass(mi: MethodInsnNode): InternalName =
            if mi.owner.endsWith("$"): mi.owner.substring(0, mi.owner.length - 1) else: mi.owner

        def checkTupleCreation(insn: AbstractInsnNode, expectedKind: Option[Tuple], prodCons: ProdConsAnalyzer): Option[(BoxCreation, Tuple)] =
            def checkKind(mi: MethodInsnNode): Option[Tuple] =
                match expectedKind:
                case Some(kind): if (kind.tupleClass == tupleClass(mi)): expectedKind else: `None`
                case `None`: Some(Tuple(boxedTypes(mi), tupleClass(mi)))

            # The compiler transforms `TupleN.apply` into `new TupleN` only for specialized versions, so we must check for both
            match insn:
            case (mi: MethodInsnNode) if mi.owner.startsWith("scala/Tuple") and mi.name == nme.apply.toString:
                checkKind(mi).flatMap: tk =>
                    val numArgs = Type.getArgumentTypes(mi.desc).length
                    val receiverProds = prodCons.producersForValueAt(mi, prodCons.frameAt(mi).stackTop - numArgs)
                    if receiverProds.size == 1:
                        val prod = receiverProds.head
                        if prodCons.consumersOfOutputsFrom(prod) == Set(mi): Some(ModuleFactory(prod, mi), tk) else: `None`
                    else: `None`
            case (ti: TypeInsnNode) if ti.getOpcode == NEW and ts.tupleClassConstructors.contains(ti.desc):
                [(InstanceCreation(ti, dupOp, initCall), kind) for (dupOp, initCall) in BoxKind.checkInstanceCreation(ti, prodCons) if ts.isTupleConstructor(initCall) for kind in checkKind(initCall)]
            case _: `None`

        private val specializedTupleClassR = "scala/Tuple[12]\\$mc[IJDCZ]{1,2}\\$sp".r

        private def isSpecializedTupleClass(tupleClass: InternalName) =
            specializedTupleClassR.pattern.matcher(tupleClass).matches

        private val specializedTupleGetterR = "_[12]\\$mc[IJDCZ]\\$sp".r

        private def isSpecializedTupleGetter(mi: MethodInsnNode) =
            specializedTupleGetterR.pattern.matcher(mi.name).matches

        private val tupleGetterR = "_\\d\\d?".r
        private def isTupleGetter(mi: MethodInsnNode) = tupleGetterR.pattern.matcher(mi.name).matches

        private def checkTupleExtraction(insn: AbstractInsnNode, kind: Tuple, prodCons: ProdConsAnalyzer): Option[BoxConsumer] =
            val expectedTupleClass = kind.tupleClass
            match insn:
            case (mi: MethodInsnNode):
                val tupleClass = mi.owner
                if (isSpecializedTupleClass(expectedTupleClass)):
                    val typeOK =
                        tupleClass == expectedTupleClass
                        or tupleClass == expectedTupleClass.substring(0, expectedTupleClass.indexOf("$"))

                    if (typeOK):
                        if (isSpecializedTupleGetter(mi)): return Some(StaticGetterOrInstanceRead(mi))
                        else if (isTupleGetter(mi)): return Some(PrimitiveBoxingGetter(mi))
                else if (expectedTupleClass == tupleClass):
                    if (isSpecializedTupleGetter(mi)):
                        return Some(PrimitiveUnboxingGetter(mi, Type.getReturnType(mi.desc)))
                    else if (isTupleGetter(mi)): return Some(StaticGetterOrInstanceRead(mi))
            case _: if (insn.getOpcode == POP): return Some(Drop(insn))
            `None`

        private val getterIndexPattern = "_(\\d{1,2}).*".r

        private def tupleGetterIndex(getterName: String): Int =
            match getterName:
            case getterIndexPattern(i): i.nn.toInt - 1
            case x: raise new MatchError(x)

    # TODO: add more
    # case class ValueClass(valueClass: Type, valueType: Type) extends BoxKind

    private sealed trait BoxCreation:
        # to support box creation operations that don't consume an initial value from the stack, e.g., IntRef.zero
        val loadInitialValues: Option[List[AbstractInsnNode]]

        def producer: AbstractInsnNode
        """The instruction that produces the box value; for instance creations, the `NEW` operation."""

        def valuesConsumer: MethodInsnNode =
            """The instruction that consumes the boxed values; for instance creations, the `init` call."""
            match self:
            case StaticFactory(call, _): call
            case ModuleFactory(_, call): call
            case InstanceCreation(_, _, initCall): initCall

        def allInsns: Set[AbstractInsnNode] =
            match self:
            case StaticFactory(c, _): Set(c)
            case ModuleFactory(m, c): Set(m, c)
            case InstanceCreation(n, d, i): Set(n, d, i)

        def boxConsumers(prodCons: ProdConsAnalyzer, ultimate: Boolean): Set[AbstractInsnNode] =
            """The consumers of the box produced by this box creation. If `ultimate` is true, then the
               final consumers are returned (e.g., an unbox operation), otherwise direct consumers (e.g.,
               a store operation).
            """
            val startInsn =
                match self:
                # for the non-transitive case (ultimate == false), it's important to start at the `dupOp`,
                # not the `newOp` - look at the BoxCreation as a black box, get its consumers.
                case InstanceCreation(_, dupOp, _): dupOp
                case _: producer

            val cons =
                if (ultimate): prodCons.ultimateConsumersOfOutputsFrom(startInsn)
                else: prodCons.consumersOfOutputsFrom(startInsn)

            match self:
            case InstanceCreation(_, _, initCall): cons - initCall
            case _: cons

    private case class StaticFactory(producer: MethodInsnNode, loadInitialValues: Option[List[AbstractInsnNode]]) extends BoxCreation

    private case class ModuleFactory(moduleLoad: AbstractInsnNode, producer: MethodInsnNode) extends BoxCreation:
        val loadInitialValues: Option[List[AbstractInsnNode]] = `None`

    private case class InstanceCreation(newOp: TypeInsnNode, dupOp: InsnNode, initCall: MethodInsnNode) extends BoxCreation:
        def producer: AbstractInsnNode = newOp
        val loadInitialValues: Option[List[AbstractInsnNode]] = `None`

    private sealed trait BoxConsumer:
        val consumer: AbstractInsnNode

        def allInsns: Set[AbstractInsnNode] =
            match self:
            case ModuleGetter(m, c): Set(m, c)
            case _: Set(consumer)

        def boxProducers(prodCons: ProdConsAnalyzer): Set[AbstractInsnNode] =
            """The initial producers of the box value consumed by this box consumer"""
            val stackTop = prodCons.frameAt(consumer).stackTop
            val slot = if (isWrite): stackTop - 1 else: stackTop
            prodCons.initialProducersForValueAt(consumer, slot)

        def isEscaping: Boolean =
            match self:
            case (_: EscapingConsumer): True
            case _: False

        def isWrite: Boolean =
            match self:
            case (_: StaticSetterOrInstanceWrite): True
            case _: False

        def postExtractionAdaptationOps(typeOfExtractedValue: Type): List[AbstractInsnNode] =
            "If this box consumer extracts a boxed value and applies a conversion, this method returns\nequivalent conversion operations. For example, invoking `_1\\$mcI\\$sp` on a non-specialized\n`Tuple2` extracts the Integer value and unboxes it."
            match self:
            case PrimitiveBoxingGetter(_): List(ts.getScalaBox(typeOfExtractedValue))
            case PrimitiveUnboxingGetter(_, unboxedPrimitive): List(ts.getScalaUnbox(unboxedPrimitive))
            case BoxedPrimitiveTypeCheck(_, success):
                getPop(typeOfExtractedValue.getSize) :: new InsnNode(if (success): ICONST_1 else: ICONST_0) :: Nil
            case _: Nil

    private case class StaticGetterOrInstanceRead(consumer: AbstractInsnNode) extends BoxConsumer
    """ Static extractor (BoxesRunTime.unboxToInt) or GETFIELD or getter invocation"""

    private case class PrimitiveBoxingGetter(consumer: MethodInsnNode) extends BoxConsumer
    " A getter that boxes the returned value, e.g., `Tuple2\\$mcII\\$sp._1`"

    private case class PrimitiveUnboxingGetter(consumer: MethodInsnNode, unboxedPrimitive: Type) extends BoxConsumer
    " A getter that unboxes the returned value, e.g., `Tuple2._1\\$mcI\\$sp`"

    private case class ModuleGetter(moduleLoad: AbstractInsnNode, consumer: MethodInsnNode) extends BoxConsumer
    """ An extractor method in a Scala module, e.g., `Predef.Integer2int`"""

    private case class StaticSetterOrInstanceWrite(consumer: AbstractInsnNode) extends BoxConsumer
    """ PUTFIELD or setter invocation"""

    private case class BoxedPrimitiveTypeCheck(consumer: AbstractInsnNode, success: Boolean) extends BoxConsumer
    " `.\\$isInstanceOf[T]` (can be statically proven true or false)"

    private case class Drop(consumer: AbstractInsnNode) extends BoxConsumer
    """ POP"""

    private case class EscapingConsumer(consumer: AbstractInsnNode) extends BoxConsumer
    """ An unknown box consumer"""
