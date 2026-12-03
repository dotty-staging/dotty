# package dotty.tools
# package backend.jvm
# package analysis
from scala.annotation import switch
from scala.collection import AbstractIterator
from scala.collection import mutable
from .org.objectweb.asm import Opcodes
from .org.objectweb.asm.tree import *
from .org.objectweb.asm.tree.analysis import *
from .dotty.tools.backend.jvm.BCodeUtils import peekStack, stackTop

open class AliasingFrame[V <: Value](nLocals: Int, nStack: Int) extends Frame[V](nLocals, nStack):
    """A subclass of Frame that tracks aliasing of values stored in local variables and on the stack.

       Note: an analysis tracking aliases is roughly 5x slower than a usual analysis (assuming a simple
       value domain with a fast merge function). For example, nullness analysis is roughly 5x slower
       than a BasicValue analysis.

       See the doc of package object `analysis` for some notes on the performance of alias analysis.
    """
    from .Opcodes import *

    override open def toString: String =
        super.toString + " - " + aliases.toList.filter(s => s != None and s.size > 1).map(_.toString).distinct.mkString(",")

    open val aliases: Array[AliasSet | Null] = new Array[AliasSet | Null](nLocals + nStack)
    """For every value the set of values that are aliases of it.

       Invariants:
        - If `aliases(i) == null` then i has no aliases. This is equivalent to having
          `aliases(i) == SingletonSet(i)`.
        - If `aliases(i) != null` then `aliases(i) contains i`.
        - If `aliases(i) contains j` then `aliases(i) eq aliases(j)`, i.e., they are references to the
          same (mutable) AliasSet.
    """

    open def aliasesOf(entry: Int): AliasSet =
        """The set of aliased values for a given entry in the `values` array."""
        match aliases(entry):
        case (set: AliasSet): set
        case None:
            init = new AliasSet(new AliasSet.SmallBitSet(entry, -1, -1, -1), 1)
            aliases(entry) := init
            init

    private def newAlias(assignee: Int, source: Int): Unit =
        """Define a new alias. For example, an assignment
             b = a
           adds b to the set of aliases of a.
        """
        removeAlias(assignee)
        sourceAliases = aliasesOf(source)
        sourceAliases += assignee
        aliases(assignee) := sourceAliases

    private def removeAlias(assignee: Int): Unit =
        """Remove an alias. For example, an assignment
             a = someUnknownValue()
           removes a from its former alias set.
           As another example, stack values are removed from their alias sets when being consumed.
        """
        if (aliases(assignee) != None):
            aliases(assignee).nn -= assignee
            aliases(assignee) := None

    private def setAliasSet(assignee: Int, set: AliasSet): Unit =
        """Define the alias set for a given value."""
        if (aliases(assignee) != None): aliases(assignee).nn -= assignee
        aliases(assignee) := set

    override open def execute(insn: AbstractInsnNode, interpreter: Interpreter[V]): Unit =
        # Make the extension methods easier to use (otherwise we have to repeat `this`.stackTop)
        def stackTop: Int = self.stackTop
        def peekStack(n: Int): V = self.peekStack(n)
        prodCons = InstructionStackEffect.forAsmAnalysis(insn, self)  # needs to be called before super.execute, see its doc
        consumed = InstructionStackEffect.cons(prodCons)
        produced = InstructionStackEffect.prod(prodCons)
        super.execute(insn, interpreter)
        match (insn.getOpcode: @switch):
        case ILOAD | LLOAD | FLOAD | DLOAD | ALOAD:
            newAlias(assignee = stackTop, source = insn.asInstanceOf[VarInsnNode].`var`)
        case IINC: removeAlias(insn.asInstanceOf[IincInsnNode].`var`)
        case DUP:
            top = stackTop
            newAlias(assignee = top, source = top - 1)
        case DUP_X1:
            top = stackTop
            newAlias(assignee = top, source = top - 1)
            newAlias(assignee = top - 1, source = top - 2)
            newAlias(assignee = top - 2, source = top)
        case DUP_X2:
            # Check if the second element on the stack is size 2
            # https://docs.oracle.com/javase/specs/jvms/se7/html/jvms-6.html#jvms-6.5.dup_x2
            isSize2 = peekStack(1).getSize == 2
            top = stackTop
            newAlias(assignee = top, source = top - 1)
            newAlias(assignee = top - 1, source = top - 2)
            if (isSize2):
                # Size 2 values on the stack only take one slot in the `values` array
                newAlias(assignee = top - 2, source = top)
            else:
                newAlias(assignee = top - 2, source = top - 3)
                newAlias(assignee = top - 3, source = top)
        case DUP2:
            isSize2 = peekStack(0).getSize == 2
            top = stackTop
            if (isSize2): newAlias(assignee = top, source = top - 1)
            else:
                newAlias(assignee = top - 1, source = top - 3)
                newAlias(assignee = top, source = top - 2)
        case DUP2_X1:
            isSize2 = peekStack(0).getSize == 2
            top = stackTop
            if (isSize2):
                newAlias(assignee = top, source = top - 1)
                newAlias(assignee = top - 1, source = top - 2)
                newAlias(assignee = top - 2, source = top)
            else:
                newAlias(assignee = top, source = top - 2)
                newAlias(assignee = top - 1, source = top - 3)
                newAlias(assignee = top - 2, source = top - 4)
                newAlias(assignee = top - 4, source = top)
                newAlias(assignee = top - 5, source = top - 1)
        case DUP2_X2:
            top = stackTop
            # https://docs.oracle.com/javase/specs/jvms/se7/html/jvms-6.html#jvms-6.5.dup2_x2
            v1isSize2 = peekStack(0).getSize == 2
            if (v1isSize2):
                newAlias(assignee = top, source = top - 1)
                newAlias(assignee = top - 1, source = top - 2)
                v2isSize2 = peekStack(1).getSize == 2
                if (v2isSize2):
                    # Form 4
                    newAlias(assignee = top - 2, source = top)
                else:
                    # Form 2
                    newAlias(assignee = top - 2, source = top - 3)
                    newAlias(assignee = top - 3, source = top)
            else:
                newAlias(assignee = top, source = top - 2)
                newAlias(assignee = top - 1, source = top - 3)
                newAlias(assignee = top - 2, source = top - 4)
                v3isSize2 = peekStack(2).getSize == 2
                if (v3isSize2):
                    # Form 3
                    newAlias(assignee = top - 3, source = top)
                    newAlias(assignee = top - 4, source = top - 1)
                else:
                    # Form 1
                    newAlias(assignee = top - 3, source = top - 5)
                    newAlias(assignee = top - 4, source = top)
                    newAlias(assignee = top - 5, source = top - 1)
        case SWAP:
            # could be written more elegantly with higher-order combinators, but thinking of performance
            top = stackTop

            def moveNextToTop(): Unit =
                nextAliases = aliases(top - 1).nn
                aliases(top) := nextAliases
                nextAliases -= top - 1
                nextAliases += top

            if (aliases(top) != None):
                topAliases = aliases(top).nn
                if (aliases(top - 1) != None): moveNextToTop() else: aliases(top) := None
                # move top to next
                aliases(top - 1) := topAliases
                topAliases -= top
                topAliases += top - 1
            else if (aliases(top - 1) != None):
                moveNextToTop()
                aliases(top - 1) := None
        case opcode:
            match (opcode: @switch):
            case ISTORE | LSTORE | FSTORE | DSTORE | ASTORE:
                # not a separate case: we re-use the code below that removes the consumed stack value from alias sets
                stackTopBefore = stackTop - produced + consumed
                local = insn.asInstanceOf[VarInsnNode].`var`
                newAlias(assignee = local, source = stackTopBefore)
                # if the value written is size 2, it overwrites the subsequent slot, which is then no
                # longer an alias of anything. see the corresponding case in `Frame.execute`.
                if (getLocal(local).getSize == 2): removeAlias(local + 1)
                # if the value at the preceding index is size 2, it is no longer valid, so we remove its
                # aliasing. see corresponding case in `Frame.execute`
                if (local > 0):
                    precedingValue = getLocal(local - 1)
                    if (precedingValue != None and precedingValue.getSize == 2): removeAlias(local - 1)
            case _: ()
            # Remove consumed stack values from aliasing sets.
            # Example: iadd
            #  - before: local1, local2, stack1, consumed1, consumed2
            #  - after:  local1, local2, stack1, produced1             // stackTop = 3
            firstConsumed = stackTop - produced + 1  # firstConsumed = 3
            for i in 0 `until` consumed: removeAlias(firstConsumed + i)  # remove aliases for 3 and 4

    override open def clearStack(): Unit =
        """When entering an exception handler, all values are dropped from the stack (and the exception
           value is pushed). The ASM analyzer invokes `firstHandlerInstructionFrame.clearStack()`. To
           ensure consistent aliasing sets, we need to remove the dropped values from aliasing sets.
        """
        var i := getLocals
        end = i + getStackSize
        while (i < end):
            removeAlias(i)
            i += 1
        super.clearStack()

    override open def merge(other: Frame[? <: V], interpreter: Interpreter[V]): Boolean =
        """Merge the AliasingFrame `other` into this AliasingFrame.

           Aliases that are common in both frames are kept. Example:

           var x, y = null
           if (...) {
             x = a
             y = a     // (x, y, a) are aliases
           } else {
             x = a
             y = b     // (x, a) and (y, b)
           }
           [...]       // (x, a) -- merge of ((x, y, a)) and ((x, a), (y, b))
        """
        # merge is the main performance hot spot of a data flow analysis.

        # in nullness analysis, super.merge (which actually merges the nullness values) takes 20% of
        # the overall analysis time.
        valuesChanged = super.merge(other, interpreter)
        # in nullness analysis, merging the alias sets takes ~55% of the analysis time. therefore, this
        # code has been heavily optimized. most of the time is spent in the `hasNext` method of the
        # andNotIterator, see its comment.

        var aliasesChanged := False
        aliasingOther = other.asInstanceOf[AliasingFrame[?]]
        numValues = getLocals + getStackSize
        # assume (a, b) are aliases both in this frame, and the other frame. when merging the alias set
        # for a, we already see that a and b will be aliases in the final result. so we can skip over
        # merging the alias set for b. in this case, while merging the sets for a, knownOk(b) will be
        # set to `true`.
        knownOk = new Array[Boolean](numValues)
        var i := 0
        while (i < numValues):
            if (not knownOk(i)):
                thisAliases = self.aliases(i)
                otherAliases = aliasingOther.aliases(i)
                if (thisAliases != None):
                    if (otherAliases == None):
                        if (thisAliases.size > 1):
                            aliasesChanged := True
                            removeAlias(i)
                    else:
                        # The iterator yields elements that are in `thisAliases` but not in `otherAliases`.
                        # As a side effect, for every index `i` that is in both alias sets, the iterator sets
                        # `knownOk(i) = true`: the alias sets for these values don't need to be merged again.
                        thisNotOtherIt = AliasSet.andNotIterator(thisAliases, otherAliases, knownOk)
                        if (thisNotOtherIt.hasNext):
                            aliasesChanged := True
                            newSet = AliasSet.empty
                            while (thisNotOtherIt.hasNext):
                                next = thisNotOtherIt.next()
                                newSet += next
                                setAliasSet(next, newSet)
            i += 1
        valuesChanged or aliasesChanged

    private def min(s: AliasSet.SmallBitSet) =
        var r := s.a
        if (s.b < r): r := s.b
        if (s.c != -1 and s.c < r): r := s.c
        if (s.d != -1 and s.d < r): r := s.d
        r

    override open def init(src: Frame[? <: V]): Frame[V] =
        super.init(src)  # very quick (just an arraycopy)
        System.arraycopy(src.asInstanceOf[AliasingFrame[?]].aliases, 0, aliases, 0, aliases.length)  # also quick
        newSets = mutable.Map.empty[AliasSet, AliasSet]
        # the rest of this method (cloning alias sets) is the second performance˙hotspot (next to
        # AliasingFrame.merge). for nullness, it takes ~20% of the analysis time.
        # the difficulty here is that we have to clone the alias sets correctly. if two values a, b are
        # aliases, then aliases(a) eq aliases(b). we need to make sure to use the same clone for the
        # two values.

        var i := 0
        while (i < aliases.length):
            set = aliases(i)
            if (set != None):
                # size cannot be 0 - alias sets are always at least singletons.
                # for sets of size 1-4, don't use the `newSets` map - lookup / update is slow
                if (set.size == 1): aliases(i) := None
                else if (set.size <= 4):
                    small = set.set.asInstanceOf[AliasSet.SmallBitSet]
                    firstOfSet = i == min(small)
                    if (firstOfSet):
                        newSet = set.clone()
                        aliases(small.a) := newSet
                        aliases(small.b) := newSet
                        if (small.c != -1): aliases(small.c) := newSet
                        if (small.d != -1): aliases(small.d) := newSet
                else if (newSets `contains` set): aliases(i) := newSets(set)
                else:
                    # the actual hot spot is the hash map operations here: this is where almost all the 20%
                    # mentioned above is spent.
                    # I also benchmarked an alternative implementation: keep an array of booleans for indexes
                    # that already contain the cloned set. iterate through all elements of the cloned set and
                    # assign the cloned set. this approach is 50% slower than using a hash map.

                    newSet = set.clone()
                    newSets(set) := newSet
                    aliases(i) := newSet
            i += 1
        self

object AliasingFrame:
    def apply[V <: Value](src: Frame[? <: V]): AliasingFrame[V] =
        """ A copy of `src`, required for implementing `AliasingAnalyzer.newFrame`"""
        frame = new AliasingFrame[V](src.getLocals, src.getMaxStackSize)
        frame.init(src)
        frame
