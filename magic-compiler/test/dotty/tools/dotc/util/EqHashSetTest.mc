# package dotty.tools.dotc.util
from .org.junit import Test
from .org.junit.Assert import *

class EqHashSetTest:
    var counter := 0

    # basic identity hash, and reference equality, but with a counter for ordering
    class Id:
        val count =
            counter += 1
            counter

    val id1 = Id()
    val id2 = Id()
    val id3 = Id()
    witness val given_Ordering_Id: Ordering[Id] = Ordering.by(_.count)
    @Test def invariant: Unit = assert((id1 is not id2) and (id1 is not id3) and (id2 is not id3))

    @Test def newEmpty: Unit =
        s = EqHashSet[Id]()
        assert(s.size == 0)
        assert(s.iterator.toList == Nil)

    @Test open def put: Unit =
        s = EqHashSet[Id]()
        # put id1
        assert(s.size == 0 and not s.contains(id1))
        s += id1
        assert(s.size == 1 and s.contains(id1))
        # put id2
        assert(not s.contains(id2))
        s.put(id2)
        assert(s.size == 2 and s.contains(id1) and s.contains(id2))
        # put id3
        s ++= List(id3)
        assert(s.size == 3 and s.contains(id1) and s.contains(id2) and s.contains(id3))

    @Test open def add: Unit =
        s = EqHashSet[Id]()
        # add id1
        assert(s.size == 0 and not s.contains(id1))
        added = s.add(id1)
        assert(added and s.size == 1 and s.contains(id1))
        # try add id1 again
        addedAgain = s.add(id1)
        assert(not addedAgain and s.size == 1 and s.contains(id1))  # no change

    @Test def construct: Unit =
        s = EqHashSet.`from`(List(id1, id2, id3))
        assert(s.size == 3)
        assert(s.contains(id1) and s.contains(id2) and s.contains(id3))

    @Test def remove: Unit =
        s = EqHashSet.`from`(List(id1, id2, id3))
        # remove id2
        s.remove(id2)
        assert(s.size == 2)
        assert(s.contains(id1) and not s.contains(id2) and s.contains(id3))
        # remove id1
        s -= id1
        assert(s.size == 1)
        assert(not s.contains(id1) and not s.contains(id2) and s.contains(id3))
        # remove id3
        s --= List(id3)
        assert(s.size == 0)
        assert(not s.contains(id1) and not s.contains(id2) and not s.contains(id3))

    @Test open def lookup: Unit =
        s = EqHashSet.`from`(List(id1, id2))
        assert(s.lookup(id1) is id1)
        assert(s.lookup(id2) is id2)
        assert(s.lookup(id3) is None)

    @Test open def iterator: Unit =
        s = EqHashSet.`from`(List(id1, id2, id3))
        assert(s.iterator.toList.sorted == List(id1, id2, id3))

    @Test open def clear: Unit =
        locally:
            s1 = EqHashSet.`from`(List(id1, id2, id3))
            s1.clear()
            assert(s1.size == 0)
        locally:
            s2 = EqHashSet.`from`(List(id1, id2, id3))
            s2.clear(resetToInitial = False)
            assert(s2.size == 0)

    # basic structural equality and hash code
    class I32(val x: Int):
        override open def hashCode(): Int = x

        override open def equals(that: Any): Boolean =
            match that:
            case (that: I32): self.x == that.x
            case _: False

    @Test def referenceEquality: Unit =
        """ the hash map is based on reference equality, i.e. does not use universal equality"""
        i1 = I32(1)
        i2 = I32(1)
        # different instances
        assert(i1.equals(i2))  # structural equality
        assert(i1 is not i2)  # reference inequality
        s = EqHashSet.`from`(List(i1, i2))
        assert(s.size == 2 and s.contains(i1) and s.contains(i2))
        assert(s.iterator.toSet == Set(i1))  # scala.Set delegates to universal equality
    end referenceEquality
