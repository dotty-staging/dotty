# package dotty.tools.dotc.util
from .org.junit import Test
from .org.junit.Assert import *

class EqHashMapTest:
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
        m = EqHashMap[Id, Int]()
        assert(m.size == 0)
        assert(m.iterator.toList == Nil)

    @Test open def update: Unit =
        m = EqHashMap[Id, Int]()
        assert(m.size == 0 and not m.contains(id1))
        m.update(id1, 1)
        assert(m.size == 1 and m(id1) == 1)
        m.update(id1, 2)  # replace value
        assert(m.size == 1 and m(id1) == 2)
        m.update(id3, 3)  # new key
        assert(m.size == 2 and m(id1) == 2 and m(id3) == 3)

    @Test open def getOrElseUpdate: Unit =
        m = EqHashMap[Id, Int]()
        # add id1
        assert(m.size == 0 and not m.contains(id1))
        added = m.getOrElseUpdate(id1, 1)
        assert(added == 1 and m.size == 1 and m(id1) == 1)
        # try add id1 again
        addedAgain = m.getOrElseUpdate(id1, 23)
        assert(addedAgain != 23 and m.size == 1 and m(id1) == 1)  # no change

    private def fullMap() =
        m = EqHashMap[Id, Int]()
        m.update(id1, 1)
        m.update(id2, 2)
        m

    @Test def remove: Unit =
        m = fullMap()
        # remove id2
        m.remove(id2)
        assert(m.size == 1)
        assert(m.contains(id1) and not m.contains(id2))
        # remove id1
        m -= id1
        assert(m.size == 0)
        assert(not m.contains(id1) and not m.contains(id2))

    @Test open def lookup: Unit =
        m = fullMap()
        assert(m.lookup(id1) == 1)
        assert(m.lookup(id2) == 2)
        assert(m.lookup(id3) == None)

    @Test open def iterator: Unit =
        m = fullMap()
        assert(m.iterator.toList.sorted == List((id1, 1), (id2, 2)))

    @Test open def clear: Unit =
        locally:
            s1 = fullMap()
            s1.clear()
            assert(s1.size == 0)
        locally:
            s2 = fullMap()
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
        """ the hash set is based on reference equality, i.e. does not use universal equality"""
        i1 = I32(1)
        i2 = I32(1)
        # different instances
        assert(i1.equals(i2))  # structural equality
        assert(i1 is not i2)  # reference inequality

        m =
            locally:
                m = EqHashMap[I32, Int]()
                m(i1) := 23
                m(i2) := 29
                m

        assert(m.size == 2 and m(i1) == 23 and m(i2) == 29)
        assert(m.keysIterator.toSet == Set(i1))  # scala.Set delegates to universal equality
    end referenceEquality
