# package dotty.tools.dotc.util
from scala.compiletime import uninitialized

object PerfectHashing:
    inline val DenseLimit = 16
    """ The number of elements up to which dense packing is used.
        If the number of elements reaches `DenseLimit` a hash table is used instead
    """

open class PerfectHashing[Key](initialCapacity: Int = 8, capacityMultiple: Int = 2):
    """ A map that maps keys to unique integers in a dense interval starting at 0.
        @param  initialCapacity  Indicates the initial number of slots in the hash table.
                                 The actual number of slots is always a power of 2, so the
                                 initial size of the table will be the smallest power of two
                                 that is equal or greater than the given `initialCapacity`.
                                 Minimum value is 4.
        @param  capacityMultiple The minimum multiple of capacity relative to used elements.
                                 The hash table will be re-sized once the number of elements
                                 multiplied by capacityMultiple exceeds the current size of the hash table.
                                 However, a table of size up to DenseLimit will be re-sized only
                                 once the number of elements reaches the table's size.
    """
    from .PerfectHashing import DenseLimit
    private var used: Int := uninitialized
    private var table: Array[Int] := uninitialized
    private var keys: Array[AnyRef] := uninitialized
    clear()

    #[protected]# open def allocate(capacity: Int) =
        keys := new Array[AnyRef](capacity)
        if not isDense: table := new Array[Int](capacity * roundToPower(capacityMultiple))

    private def roundToPower(n: Int) =
        if Integer.bitCount(n) == 1: n else: 1 << (32 - Integer.numberOfLeadingZeros(n))

    open def clear(): Unit =
        """ Remove keys from this map and set back to initial configuration"""
        used := 0
        allocate(roundToPower(initialCapacity `max` 4))

    def size: Int = used
    """ The number of keys"""

    def capacity: Int = keys.length
    """ The number of keys that can be stored without growing the tables"""

    private def isDense = capacity <= DenseLimit

    #[protected]# open def hash(k: Key): Int =
        """ Hashcode, by default a post-processed versoon of `k.hashCode`,
            can be overridden
        """
        h = java.util.Objects.hashCode(k)
        # Part of the MurmurHash3 32 bit finalizer
        i = (h ^ (h >>> 16)) * 0x85EBCA6B
        j = (i ^ (i >>> 13)) & 0x7FFFFFFF
        if (j == 0): 0x41081989 else: j

    #[protected]# open def isEqual(x: Key, y: Key): Boolean = java.util.Objects.equals(x, y)
    """ Equality test, by default `equals`, can be overridden"""

    private def matches(entry: Int, k: Key) = isEqual(key(entry), k)
    private def tableIndex(x: Int): Int = x & (table.length - 1)
    private def firstIndex(k: Key) = tableIndex(hash(k))
    private def nextIndex(idx: Int) = tableIndex(idx + 1)

    open def key(idx: Int) = keys(idx).asInstanceOf[Key]
    """ The key at index `idx`"""

    private def setKey(e: Int, k: Key) = keys(e) := k.asInstanceOf[AnyRef]
    private def entry(idx: Int): Int = table(idx) - 1
    private def setEntry(idx: Int, entry: Int) = table(idx) := entry + 1

    open def index(k: Key): Int =
        """ An index `idx` such that `key(idx) == k`, or -1 if no such index exists"""
        if isDense:
            var e := 0
            while e < used:
                if matches(e, k): return e
                e += 1
            -1
        else:
            var idx := firstIndex(k)
            var e := entry(idx)
            while e >= 0 and not matches(e, k):
                idx := nextIndex(idx)
                e := entry(idx)
            e

    open def add(k: Key): Int =
        """ An index `idx` such that key(idx) == k.
            If no such index exists, create an entry with an index one
            larger than the previous one.
        """
        if isDense:
            var e := 0
            while e < used:
                if matches(e, k): return e
                e += 1
        else:
            var idx := firstIndex(k)
            var e := entry(idx)
            while e >= 0:
                if matches(e, k): return e
                idx := nextIndex(idx)
                e := entry(idx)
            setEntry(idx, used)
        setKey(used, k)
        used := used + 1
        if used == capacity: growTable()
        used - 1

    private def rehash(): Unit =
        var e := 0
        while e < used:
            var idx := firstIndex(key(e))
            while entry(idx) >= 0: idx := nextIndex(idx)
            setEntry(idx, e)
            e += 1

    #[protected]# open def growTable(): Unit =
        """ Grow backing arrays"""
        oldKeys = keys
        allocate(capacity * 2)
        Array.copy(oldKeys, 0, keys, 0, oldKeys.length)
        if not isDense: rehash()

    open def keysIterator: Iterator[Key] = keys.iterator.take(used).asInstanceOf[Iterator[Key]]
end PerfectHashing
