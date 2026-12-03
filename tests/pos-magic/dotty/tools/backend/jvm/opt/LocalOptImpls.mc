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

object LocalOptImpls:
    def minimalRemoveUnreachableCode(method: MethodNode, ownerClassName: InternalName, callGraph: CallGraph): Boolean =
        """Remove unreachable code from a method.

           This implementation only removes instructions that are unreachable for an ASM analyzer /
           interpreter. This ensures that future analyses will not produce `null` frames. The inliner
           depends on this property.

           @return A set containing the eliminated instructions
        """
        # In principle, for the inliner, a single removeUnreachableCodeImpl would be enough. But that
        # would potentially leave behind stale handlers (empty try block) which is not legal in the
        # classfile. So we run both removeUnreachableCodeImpl and removeEmptyExceptionHandlers.
        if (method.instructions.size == 0): return False  # fast path for abstract methods
        if (OptimizerUtils.isDceDone(method)): return False  # we know there is no unreachable code

        # For correctness, after removing unreachable code, we have to eliminate empty exception
        # handlers, see scaladoc of def methodOptimizations. Removing a live handler may render more
        # code unreachable and therefore requires running another round.
        def removalRound(): Boolean =
            insnsRemoved = removeUnreachableCodeImpl(method, ownerClassName, callGraph)
            if (insnsRemoved):
                removeHandlersResult = removeEmptyExceptionHandlers(method)
                if (removeHandlersResult.liveHandlerRemoved): removalRound()
            # Note that `removeUnreachableCodeImpl` adds `LABEL_REACHABLE_STATUS` to label.status fields. We don't clean up
            # this flag here (in `minimalRemoveUnreachableCode`), we rely on that being done later in `methodOptimizations`.
            insnsRemoved

        changed = removalRound()
        if (changed): removeUnusedLocalVariableNodes(method)()
        OptimizerUtils.setDceDone(method)
        changed

    def removeUnreachableCodeImpl(method: MethodNode, ownerClassName: InternalName, callGraph: CallGraph): Boolean =
        """Removes unreachable basic blocks, returns `true` if instructions were removed.

           When this method returns, each `labelNode.getLabel` has a status set whether the label is live
           or not. This can be queried using `OptimizerUtils.isLabelReachable`.
        """
        size = method.instructions.size
        # queue of instruction indices where analysis should start
        var queue := new Array[Int](8)
        var top := -1

        def enq(i: Int): Unit =
            if (top == queue.length - 1): queue := Array.copyOf(queue, queue.length * 2)
            top += 1
            queue(top) := i

        def deq(): Int =
            r = queue(top)
            top -= 1
            r

        handlers = new Array[mutable.ArrayBuffer[TryCatchBlockNode]](size)
        tcbIt = method.tryCatchBlocks.iterator()
        while (tcbIt.hasNext):
            tcb = tcbIt.next()
            var i := method.instructions.indexOf(tcb.start)
            e = method.instructions.indexOf(tcb.end)
            while (i < e):
                var insnHandlers := handlers(i)
                if (insnHandlers == None):
                    insnHandlers := mutable.ArrayBuffer.empty[TryCatchBlockNode]
                    handlers(i) := insnHandlers
                insnHandlers += tcb
                i += 1
        visited = mutable.BitSet.empty
        def enqInsn(insn: AbstractInsnNode): Unit = enqInsnIndex(method.instructions.indexOf(insn))

        def enqInsnIndex(insnIndex: Int): Unit =
            if (insnIndex < size and not visited.contains(insnIndex)): enq(insnIndex)

        #[ Subroutines are jumps, historically used for `finally` (https://www.artima.com/underthehood/finally.html)
         *   - JSR pushes the return address (next instruction) on the stack and jumps to a label
         *   - The subroutine typically saves the address to a local variable (ASTORE x)
         *   - The subroutine typically jumps back to the return address using `RET x`, where `x` is the local variable
         *
         * However, the JVM spec does not require subroutines to `RET x` to their caller, they could return back to an
         * outer subroutine caller (nested subroutines), or `RETURN`, or use a static jump. Static analysis of subroutines
         * is therefore complex (https://www21.in.tum.de/~kleing/papers/KleinW-TPHOLS03.pdf).
         *
         * The asm.Analyzer however makes the assumption that subroutines only occur in the shape emitted by early
         * javac, i.e., `RET` always returns to the next enclosing caller. So we do that as well.
        ]#

        enq(0)
        while (top != -1):  # TODO suspicious: top never updated in the loop...
            insnIndex = deq()
            insn = method.instructions.get(insnIndex)
            visited.addOne(insnIndex)
            if (insn.getOpcode == -1): #[ frames, labels, line numbers ]# enqInsnIndex(insnIndex + 1)
            else:
                match insn:
                case (j: JumpInsnNode):
                    enqInsn(j.label)
                    # For conditional jumps the successor is also a possible control flow target.
                    # The successor of a JSR is also enqueued, see subroutine shape assumption above.
                    if (j.getOpcode != GOTO): enqInsnIndex(insnIndex + 1)
                case (l: LookupSwitchInsnNode):
                    var j := 0
                    while (j < l.labels.size):
                        enqInsn(l.labels.get(j))
                        j += 1
                    enqInsn(l.dflt)
                case (t: TableSwitchInsnNode):
                    var j := 0
                    while (j < t.labels.size):
                        enqInsn(t.labels.get(j))
                        j += 1
                    enqInsn(t.dflt)
                case (r: VarInsnNode) if r.getOpcode == RET: ()
                # the target is already enqueued, see subroutine shape assumption above

                case _: if (insn.getOpcode != ATHROW and not isReturn(insn)): enqInsnIndex(insnIndex + 1)
            insnHandlers = handlers(insnIndex)
            if (insnHandlers != None): insnHandlers.foreach(h => enqInsn(h.handler))

        def dce(): Boolean =
            var i := 0
            var changed := False
            itr = method.instructions.iterator()
            while (itr.hasNext):
                insn = itr.next()
                isLive = visited.contains(i)
                match insn:
                case (l: LabelNode):
                    # label nodes are not removed: they might be referenced for example in a LocalVariableNode
                    if (isLive): OptimizerUtils.setLabelReachable(l) else: OptimizerUtils.clearLabelReachable(l)
                case (_: LineNumberNode): ()
                case _:
                    if (not isLive or insn.getOpcode == NOP):
                        # Instruction iterators allow removing during iteration.
                        # Removing is O(1): instructions are doubly linked list elements.
                        itr.remove()
                        changed := True
                        match insn:
                        case (invocation: MethodInsnNode): callGraph.removeCallsite(invocation, method)
                        case (indy: InvokeDynamicInsnNode): callGraph.removeClosureInstantiation(indy, method)
                        case _: ()
                i += 1
            changed

        dce()

    def removeEmptyExceptionHandlers(method: MethodNode): RemoveHandlersResult =
        """Remove exception handlers that cover empty code blocks. A block is considered empty if it
           consists only of labels, frames, line numbers, nops and gotos.

           There are no executable instructions that we can assume don't throw (e.g., ILOAD). The JVM spec
           basically says that a VirtualMachineError may be thrown at any time:
             https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-6.html#jvms-6.3

           Note that no instructions are eliminated.

           Returns a pair of booleans (handlerRemoved, liveHandlerRemoved)

           The `liveHandlerRemoved` result depends on `removeUnreachableCode` being executed
           before, so that `OptimizerUtils.isLabelReachable` gives a correct answer.
        """
        #[ True if there exists code between start and end. ]#
        @tailrec def containsExecutableCode(start: AbstractInsnNode, end: LabelNode): Boolean =
            start != end and:
                match (start.getOpcode: @switch):
                # FrameNode, LabelNode and LineNumberNode have opcode == -1.
                case -1 | GOTO: containsExecutableCode(start.getNext, end)
                case _: True

        var result: RemoveHandlersResult := RemoveHandlersResult.NoneRemoved
        handlersIter = method.tryCatchBlocks.iterator
        while (handlersIter.hasNext):
            handler = handlersIter.next()
            if (not containsExecutableCode(handler.start, handler.end)):
                if (not result.handlerRemoved): result := RemoveHandlersResult.HandlerRemoved
                if (not result.liveHandlerRemoved and OptimizerUtils.isLabelReachable(handler.start)):
                    result := RemoveHandlersResult.LiveHandlerRemoved
                handlersIter.remove()
        result

    sealed abstract class RemoveHandlersResult:
        def handlerRemoved: Boolean = False
        def liveHandlerRemoved: Boolean = False

    object RemoveHandlersResult:
        object NoneRemoved extends RemoveHandlersResult

        object HandlerRemoved extends RemoveHandlersResult:
            override def handlerRemoved: Boolean = True

        object LiveHandlerRemoved extends RemoveHandlersResult:
            override def handlerRemoved: Boolean = True
            override def liveHandlerRemoved: Boolean = True

    def removeUnusedLocalVariableNodes(method: MethodNode)(firstLocalIndex: Int = parametersSize(method), renumber: Int => Int = identity): Boolean =
        """Remove all non-parameter entries from the local variable table which denote variables that are
           not actually read or written.

           Note that each entry in the local variable table has a start, end and index. Two entries with
           the same index, but distinct start / end ranges are different variables, they may have not the
           same type or name.
        """
        @tailrec def variableIsUsed(start: AbstractInsnNode, end: LabelNode, varIndex: Int): Boolean =
            start != end and:
                match start:
                case (v: VarInsnNode) if v.`var` == varIndex: True
                case (i: IincInsnNode) if i.`var` == varIndex: True
                case _: variableIsUsed(start.getNext, end, varIndex)

        initialNumVars = method.localVariables.size
        localsIter = method.localVariables.iterator
        while (localsIter.hasNext):
            local = localsIter.next()
            index = local.index
            # parameters and `this` (the lowest indices, starting at 0) are never removed or renumbered
            if (index >= firstLocalIndex):
                def previousOrSelf(insn: AbstractInsnNode) =
                    match insn.getPrevious:
                    case None: insn
                    case i: i

                storeInsn = previousOrSelf(local.start)  # the start index is after the store, see scala/scala#8897
                used = variableIsUsed(storeInsn, local.end, index)
                if (not used): localsIter.remove()
                else if (renumber(index) != index): local.index := renumber(index)
        method.localVariables.size != initialNumVars

    def compactLocalVariables(method: MethodNode): Boolean =
        """Compact the local variable slots used in the method's implementation. This prevents having
           unused slots for example after eliminating unreachable code.

           This transformation reduces the size of the frame for invoking the method. For example, if the
           method has an ISTORE instruction to the local variable 3, the maxLocals of the method is at
           least 4, even if some local variable slots below 3 are not used by any instruction.

           This could be improved by doing proper register allocation.
        """
        # This array is built up to map local variable indices from old to new.
        renumber = collection.mutable.ArrayBuffer.empty[Int]

        # Add the index of the local variable used by `varIns` to the `renumber` array.
        def addVar(varIns: AbstractInsnNode, slot: Int): Unit =
            index = slot
            isWide = isSize2LoadOrStore(varIns.getOpcode)
            # Ensure the length of `renumber`. Unused variable indices are mapped to -1.
            minLength = if (isWide): index + 2 else: index + 1
            for _ in renumber.length `until` minLength: renumber += -1
            renumber(index) := index
            if (isWide): renumber(index + 1) := index

        # first phase: collect all used local variables. if the variable at index x is used, set
        # renumber(x) = x, otherwise renumber(x) = -1. if the variable is wide (long or double), set
        # renumber(x+1) = x.

        firstLocalIndex = parametersSize(method)
        for i in 0 `until` firstLocalIndex: renumber += i  # parameters and `this` are always used.
        method.instructions.iterator.asScala.foreach:
            case VarInstruction(varIns, slot): addVar(varIns, slot)
            case _: ()
        # assign the next free slot to each used local variable.
        # for example, rewrite (0, 1, -1, 3, -1, 5) to (0, 1, -1, 2, -1, 3).

        var nextIndex := firstLocalIndex
        for i in firstLocalIndex `until` renumber.length:
            if renumber(i) != -1:
                renumber(i) := nextIndex
                nextIndex += 1
        # Update the local variable descriptors according to the renumber table, and eliminate stale entries
        removedLocalVariableDescriptors = removeUnusedLocalVariableNodes(method)(firstLocalIndex, renumber)
        if (nextIndex == renumber.length): removedLocalVariableDescriptors
        else:
            # update variable instructions according to the renumber table
            method.maxLocals := nextIndex
            method.instructions.iterator.asScala.foreach:
                case VarInstruction(varIns, slot):
                    oldIndex = slot
                    if (oldIndex >= firstLocalIndex and renumber(oldIndex) != oldIndex):
                        match varIns:
                        case (vi: VarInsnNode): vi.`var` := renumber(slot)
                        case (ii: IincInsnNode): ii.`var` := renumber(slot)
                        case x: raise new MatchError(x)
                case _: ()
            True

    def removeEmptyLineNumbers(method: MethodNode): Boolean =
        """Removes LineNumberNodes that don't describe any executable instructions.

           As a side effect, this traversal removes the `LABEL_REACHABLE_STATUS` flag from all label's
           `status` fields.

           This method expects (and asserts) that the `start` label of each LineNumberNode is the
           lexically preceding label declaration.
        """
        @tailrec def isEmpty(node: AbstractInsnNode): Boolean =
            match node.getNext:
            case None: True
            case (_: LineNumberNode): True
            case n if n.getOpcode >= 0: False
            case n: isEmpty(n)

        initialSize = method.instructions.size
        iterator = method.instructions.iterator
        var previousLabel: LabelNode | Null := None
        while (iterator.hasNext):
            match iterator.next:
            case (label: LabelNode):
                OptimizerUtils.clearLabelReachable(label)
                previousLabel := label
            case (line: LineNumberNode) if isEmpty(line):
                assert(line.start == previousLabel)
                iterator.remove()
            case _: ()
        method.instructions.size != initialSize

    def simplifyJumps(method: MethodNode): Boolean =
        """Apply various simplifications to branching instructions."""
        allHandlers = method.tryCatchBlocks.asScala.toSet
        # A set of all exception handlers that guard the current instruction, required for simplifyGotoReturn
        var activeHandlers := Set.empty[TryCatchBlockNode]
        jumpInsns = mutable.LinkedHashMap.empty[JumpInsnNode, Boolean]
        for insn in method.instructions.iterator.asScala:
            match insn:
            case (l: LabelNode):
                activeHandlers ++= allHandlers.filter(_.start == l)
                activeHandlers := activeHandlers.filter(_.end != l)
            case (ji: JumpInsnNode): jumpInsns(ji) := activeHandlers.nonEmpty
            case _: ()
        var _jumpTargets: Set[AbstractInsnNode] | Null := None

        def jumpTargets =
            if (_jumpTargets == None): _jumpTargets := jumpInsns.keysIterator.map(_.label).toSet
            _jumpTargets.nn

        def removeJumpFromMap(jump: JumpInsnNode): Unit =
            jumpInsns.subtractOne(jump)
            _jumpTargets := None

        def replaceJumpByPop(jump: JumpInsnNode): Unit =
            removeJumpAndAdjustStack(method, jump)
            removeJumpFromMap(jump)

        #[
         * Removes a conditional jump if it is followed by a GOTO to the same destination.
         *
         *      CondJump l;  [nops];  GOTO l;  [...]
         *      POP*;        [nops];  GOTO l;  [...]
         *
         * Introduces 1 or 2 POP instructions, depending on the number of values consumed by the CondJump.
        ]#
        def simplifyThenElseSameTarget(insn: AbstractInsnNode): Boolean =
            match insn:
            case ConditionalJump(jump):
                match nextExecutableInstruction(insn):
                case Some(Goto(elseJump)) if sameTargetExecutableInstruction(jump, elseJump):
                    replaceJumpByPop(jump)
                    True
                case _: False
            case _: False

        #[
         * Replace jumps to a sequence of GOTO instructions by a jump to the final destination.
         *
         * {{{
         *      Jump l;  [any ops];  l: GOTO m;  [any ops];  m: GOTO n;  [any ops];   n: NotGOTO; [...]
         *   => Jump n;  [rest unchanged]
         * }}}
         *
         * If there's a loop of GOTOs, the initial jump is replaced by one of the labels in the loop.
        ]#
        def collapseJumpChains(insn: AbstractInsnNode): Boolean =
            match insn:
            case JumpNonJsr(jump):
                target = finalJumpTarget(jump)
                if (jump.label == target): False
                else:
                    jump.label := target
                    _jumpTargets := None
                    True
            case _: False

        #[
         * Eliminates unnecessary jump instructions
         *
         * {{{
         *      Jump l;  [nops];  l: [...]
         *   => POP*;    [nops];  l: [...]
         * }}}
         *
         * Introduces 0, 1 or 2 POP instructions, depending on the number of values consumed by the Jump.
        ]#
        def removeJumpToSuccessor(insn: AbstractInsnNode): Boolean =
            match insn:
            case JumpNonJsr(jump) if nextExecutableInstruction(jump, alsoKeep = Set(jump.label)) `contains` jump.label:
                replaceJumpByPop(jump)
                True
            case _: False

        #[
         * If the "else" part of a conditional branch is a simple GOTO, negates the conditional branch
         * and eliminates the GOTO.
         *
         * {{{
         *      CondJump l;         [nops, no jump targets];  GOTO m;  [nops];  l: [...]
         *   => NegatedCondJump m;  [nops, no jump targets];           [nops];  l: [...]
         * }}}
         *
         * Note that no jump targets are allowed in the first [nops] section. Otherwise, there could
         * be some other jump to the GOTO, and eliminating it would change behavior.
        ]#
        def simplifyBranchOverGoto(insn: AbstractInsnNode, inTryBlock: Boolean): Boolean =
            match insn:
            case ConditionalJump(jump):
                # don't skip over jump targets, see doc comment
                match nextExecutableInstruction(jump, alsoKeep = jumpTargets):
                case Some(Goto(goto)):
                    if (nextExecutableInstruction(goto, alsoKeep = Set(jump.label)).contains(jump.label)):
                        newJump = new JumpInsnNode(negateJumpOpcode(jump.getOpcode), goto.label)
                        method.instructions.set(jump, newJump)
                        removeJumpFromMap(jump)
                        jumpInsns(newJump) := inTryBlock
                        replaceJumpByPop(goto)
                        True
                    else: False
                case _: False
            case _: False

        #[
         * Inlines xRETURN and ATHROW
         *
         * {{{
         *      GOTO l;            [any ops];  l: xRETURN/ATHROW
         *   => xRETURN/ATHROW;    [any ops];  l: xRETURN/ATHROW
         * }}}
         *
         * inlining is only done if the GOTO instruction is not part of a try block, otherwise the
         * rewrite might change the behavior. For xRETURN, the reason is that return instructions may throw
         * an IllegalMonitorStateException, as described here:
         *   https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-6.html#jvms-6.5.return
        ]#
        def simplifyGotoReturn(instruction: AbstractInsnNode, inTryBlock: Boolean): Boolean =
            not inTryBlock and:
                match instruction:
                case Goto(jump):
                    match nextExecutableInstruction(jump.label):
                    case Some(target):
                        if (isReturn(target) or target.getOpcode == ATHROW):
                            method.instructions.set(jump, target.clone(None))
                            removeJumpFromMap(jump)
                            True
                        else: False
                    case _: False
                case _: False

        #[
         * Replace conditional jump instructions with GOTO or NOP if statically known to be true or false.
         *
         * {{{
         *      ICONST_0; IFEQ l;
         *   => ICONST_0; POP; GOTO l;
         *
         *      ICONST_1; IFEQ l;
         *   => ICONST_1; POP;
         * }}}
         *
         * Note that the LOAD/POP pairs will be removed later by `eliminatePushPop`, and the code between
         * the GOTO and `l` will be removed by DCE (if it's not jumped into from somewhere else).
        ]#
        def simplifyConstantConditions(instruction: AbstractInsnNode): Boolean =
            def replace(jump: JumpInsnNode, success: Boolean): Boolean =
                if (success): method.instructions.insert(jump, new JumpInsnNode(GOTO, jump.label))
                replaceJumpByPop(jump)
                True

            match instruction:
            case ConditionalJump(jump):
                match previousExecutableInstruction(instruction, jumpTargets):
                case Some(prev):
                    prevOp = prev.getOpcode
                    isIConst = prevOp >= ICONST_M1 and prevOp <= ICONST_5
                    if jump.getOpcode == IFNULL and prevOp == ACONST_NULL: replace(jump, success = True)
                    else if jump.getOpcode == IFNONNULL and prevOp == ACONST_NULL: replace(jump, success = False)
                    else if jump.getOpcode == IFEQ and isIConst: replace(jump, success = prevOp == ICONST_0)
                    else if jump.getOpcode == IFNE and isIConst: replace(jump, success = prevOp != ICONST_0)
                    else: #[ TODO: we also have IFLE, IF_?CMP* and friends, but how likely are they to be profitably optimizeable? ]# False
                case _: False
            case _: False

        def run(): Boolean =
            var changed := False
            # `.toList` because we're modifying the map while iterating over it
            for (jumpInsn, inTryBlock) in jumpInsns.toList:
                if jumpInsns.contains(jumpInsn) and isJumpNonJsr(jumpInsn):
                    var jumpRemoved := simplifyThenElseSameTarget(jumpInsn)
                    if (not jumpRemoved):
                        changed := collapseJumpChains(jumpInsn) or changed
                        jumpRemoved := removeJumpToSuccessor(jumpInsn)
                        if (not jumpRemoved):
                            changed := simplifyBranchOverGoto(jumpInsn, inTryBlock) or changed
                            changed := simplifyGotoReturn(jumpInsn, inTryBlock) or changed
                            changed := simplifyConstantConditions(jumpInsn) or changed
                    changed ||= jumpRemoved
            if (changed): run()
            changed

        run()
