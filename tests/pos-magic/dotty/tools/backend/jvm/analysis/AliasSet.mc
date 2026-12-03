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

open class AliasSet(var set: Object | Null #[SmallBitSet | Array[Long]]#, var size: Int):
    """An efficient mutable bit set.

       @param set  Either a SmallBitSet or an Array[Long]
       @param size The size of the set, useful for performance of certain operations
    """
    from .AliasSet import *
    override open def toString: String = iterator.toSet.mkString("<", ",", ">")

    open def iterator: IntIterator = andNotIterator(self, empty, None)
    """An iterator for the elements of this bit set. Note that only one iterator can be used at a
       time. Also make sure not to change the underlying AliasSet during iteration.
    """

    open def +=(value: Int): Unit =
        match (set: @unchecked):
        case (s: SmallBitSet):
            match (size: @switch):
            case 0:
                s.a := value
                size := 1
            case 1:
                if (value != s.a):
                    s.b := value
                    size := 2
            case 2:
                if (value != s.a and value != s.b):
                    s.c := value
                    size := 3
            case 3:
                if (value != s.a and value != s.b and value != s.c):
                    s.d := value
                    size := 4
            case 4:
                if (value != s.a and value != s.b and value != s.c and value != s.d):
                    self.set := bsEmpty
                    self.size := 0
                    bsAdd(self, s.a)
                    bsAdd(self, s.b)
                    bsAdd(self, s.c)
                    bsAdd(self, s.d)
                    bsAdd(self, value)
        case (_: Array[Long]): bsAdd(self, value)

    open def -=(value: Int): Unit =
        match (set: @unchecked):
        case (s: SmallBitSet):
            match (size: @switch):
            case 0: ()
            case 1:
                if (value == s.a):
                    s.a := -1
                    size := 0
            case 2:
                if (value == s.a):
                    s.a := s.b
                    s.b := -1
                    size := 1
                else if (value == s.b):
                    s.b := -1
                    size := 1
            case 3:
                if (value == s.a):
                    s.a := s.b
                    s.b := s.c
                    s.c := -1
                    size := 2
                else if (value == s.b):
                    s.b := s.c
                    s.c := -1
                    size := 2
                else if (value == s.c):
                    s.c := -1
                    size := 2
            case 4:
                if (value == s.a):
                    s.a := s.b
                    s.b := s.c
                    s.c := s.d
                    s.d := -1
                    size := 3
                else if (value == s.b):
                    s.b := s.c
                    s.c := s.d
                    s.d := -1
                    size := 3
                else if (value == s.c):
                    s.c := s.d
                    s.d := -1
                    size := 3
                else if (value == s.d):
                    s.d := -1
                    size := 3
        case (_: Array[Long]):
            bsRemove(self, value)
            if (self.size == 4): self.set := bsToSmall(self.set.asInstanceOf[Array[Long]])

    override open def clone(): AliasSet =
        val resSet: Object =
            match (set: @unchecked):
            case (s: SmallBitSet): new SmallBitSet(s.a, s.b, s.c, s.d)
            case (bits: Array[Long]): bits.clone()

        new AliasSet(resSet, self.size)

object AliasSet:
    def empty = new AliasSet(new SmallBitSet(-1, -1, -1, -1), 0)

    class SmallBitSet(var a: Int, var b: Int, var c: Int, var d: Int):
        override def toString = s"({a}, {b}, {c}, {d})"

    private def bsEmpty: Array[Long] = new Array[Long](1)

    private def bsEnsureCapacity(set: Array[Long], index: Int): Array[Long] =
        if (index < set.length): set
        else:
            var newLength := set.length
            while (index >= newLength): newLength *= 2
            Array.copyOf(set, newLength)

    private def bsAdd(set: AliasSet, bit: Int): Unit =
        bits = set.set.asInstanceOf[Array[Long]]
        index = bit >> 6
        resSet = bsEnsureCapacity(bits, index)
        before = resSet(index)
        result = before | ((1: Long) << bit)
        if (result != before):
            resSet(index) := result
            set.set := resSet
            set.size += 1

    private def bsRemove(set: AliasSet, bit: Int): Unit =
        bits = set.set.asInstanceOf[Array[Long]]
        index = bit >> 6
        if (index < bits.length):
            before = bits(index)
            result = before & ~((1: Long) << bit)
            if (result != before):
                bits(index) := result
                set.size -= 1

    private def bsContains(set: Array[Long], bit: Int): Boolean =
        index = bit >> 6
        bit >= 0 and index < set.length and (set(index) & ((1: Long) << bit)) != (0: Long)

    #  var sizesHist: Array[Int] = new Array[Int](1000)

    private def bsToSmall(bits: Array[Long]): SmallBitSet | Null =
        """Convert a bit array to a SmallBitSet. Requires the bit array to contain exactly four bits."""
        var a := -1
        var b := -1
        var c := -1
        var i := 0
        end = bits.length * 64
        while (i < end):
            if (bsContains(bits, i)):
                if (a == -1): a := i
                else if (b == -1): b := i
                else if (c == -1): c := i
                else: return new SmallBitSet(a, b, c, i)
            i += 1
        None

    private class AndNotIt(setA: AliasSet, setB: AliasSet, thisAndOther: Array[Boolean] | Null) extends IntIterator:
        """An iterator that yields the elements that are in one bit set and not in another (&~)."""
        # values in the first bit set
        private var a := -1
        private var b := -1
        private var c := -1
        private var d := -1
        private var xs: Array[Long] | Null := None
        # values in the second bit set
        private var notA := -1
        private var notB := -1
        private var notC := -1
        private var notD := -1
        private var notXs: Array[Long] | Null := None
        # holds the next value of `x`, `y` or `z` that should be returned. assigned in hasNext
        private var abcdNext := -1
        # counts through elements in the `xs` bit set
        private var i := 0
        # true if the current value of `i` should be returned by this iterator
        private var iValid := False
        match (setA.set: @unchecked):
        case (s: SmallBitSet):
            a := s.a
            b := s.b
            c := s.c
            d := s.d
        case (bits: Array[Long]): xs := bits
        match (setB.set: @unchecked):
        case (s: SmallBitSet):
            notA := s.a
            notB := s.b
            notC := s.c
            notD := s.d
        case (bits: Array[Long]): notXs := bits
        # for each value that exists both in this AND (&) the other bit, `thisAndOther` is set to true.
        # hacky side effect, used for performance of AliasingFrame.merge.
        private def setThisAndOther(x: Int): Unit = if (thisAndOther != None): thisAndOther(x) := True

        private def checkABCD(x: Int, num: Int): Boolean =
            # assert(x == a && num == 1 || x == b && num == 2 || ...)
            x != -1 and:
                otherHasA =
                    x == notA or x == notB or x == notC or x == notD or (notXs != None and bsContains(notXs.nn, x))

                if (otherHasA): setThisAndOther(x) else: abcdNext := x
                match (num: @switch):
                case 1: a := -1
                case 2: b := -1
                case 3: c := -1
                case 4: d := -1
                not otherHasA

        # main performance hot spot
        private def checkXs =
            (xs != None) and:
                end = xs.nn.length * 64
                while:
                    i < end and:
                        index = i >> 6
                        if (xs.nn(index) == (0: Long)):  # boom. for nullness, this saves 35% of the overall analysis time.
                            i := ((index + 1) << 6) - 1  # -1 required because i is incremented in the loop body
                            True
                        else:
                            mask = (1: Long) << i
                            # if (mask > xs(index)) we could also advance i to the next value, but that didn't pay off in benchmarks
                            thisHasI = (xs.nn(index) & mask) != (0: Long)
                            not thisHasI or:
                                otherHasI =
                                    i == notA or i == notB or i == notC or i == notD
                                    or (notXs != None and index < notXs.nn.length and (notXs.nn(index) & mask) != (0: Long))

                                if (otherHasI): setThisAndOther(i)
                                otherHasI
                : i += 1
                iValid := i < end
                iValid

        # this is the main hot spot of alias analysis. for nullness, 38% of the overall analysis time
        # is spent here. within hasNext, almost the entire time is spent in `checkXs`.
        #
        def hasNext: Boolean =
            iValid or abcdNext != -1 or checkABCD(a, 1) or checkABCD(b, 2) or checkABCD(c, 3) or checkABCD(d, 4)
            or checkXs

        def next(): Int =
            if (hasNext):
                if (abcdNext != -1):
                    r = abcdNext
                    abcdNext := -1
                    r
                else:
                    r = i
                    i += 1
                    iValid := False
                    r
            else: Iterator.empty.next()

    #  The number of bits in a bit array. Useful for debugging.
    #  def bsSize(bits: Array[Long]) = {
    #    var r = 0
    #    var i = 0
    #    while (i < bits.length) {
    #      r += java.lang.Long.bitCount(bits(i))
    #      i += 1
    #    }
    #    r
    #  }

    def andNotIterator(a: AliasSet, b: AliasSet, thisAndOther: Array[Boolean] | Null): IntIterator =
        new AndNotIt(a, b, thisAndOther)
    """An iterator returning the elements in a that are not also in b (a &~ b).

       If `thisAndOther` is non-null, the iterator sets thisAndOther(i) to true for every value that
       is both in a and b (&).
    """
