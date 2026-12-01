# package dotty.tools.dotc.util
object EqHashSet:
    def `from`[T](xs: IterableOnce[T]): EqHashSet[T] =
        set = new EqHashSet[T]
        set ++= xs
        set

class EqHashSet[T](initialCapacity: Int = 8, capacityMultiple: Int = 2) extends GenericHashSet[T](initialCapacity, capacityMultiple):
    """ @param  initialCapacity  Indicates the initial number of slots in the hash table.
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
    from .GenericHashSet import DenseLimit

    def hash(key: T): Int =
        """ System's identity hashcode left shifted by 1"""
        System.identityHashCode(key) << 1

    def isEqual(x: T, y: T): Boolean = x.asInstanceOf[AnyRef] `eq` y.asInstanceOf[AnyRef]
    """ reference equality"""

    private def index(x: Int): Int = x & (table.length - 1)
    """ Turn hashcode `x` into a table index"""

    private def firstIndex(x: T) = if isDense: 0 else: index(hash(x))

    private def nextIndex(idx: Int) =
        Stats.record(statsItem("miss"))
        index(idx + 1)

    private def entryAt(idx: Int): T | Null = table(idx).asInstanceOf[T | Null]
    private def setEntry(idx: Int, x: T) = table(idx) := x.asInstanceOf[AnyRef | Null]

    override def lookup(x: T): T | Null =
        Stats.record(statsItem("lookup"))
        var idx := firstIndex(x)
        var e: T | Null := entryAt(idx)
        while e != None:
            if isEqual(e, x): return e
            idx := nextIndex(idx)
            e := entryAt(idx)
        None

    private def addEntryAt(idx: Int, x: T): T =
        """ Add entry at `x` at index `idx`"""
        Stats.record(statsItem("addEntryAt"))
        setEntry(idx, x)
        used += 1
        if used > limit: growTable()
        x

    override def add(x: T): Boolean =
        """ attempts to put `x` in the Set, if it was not entered before, return true, else return false."""
        Stats.record(statsItem("enter"))
        var idx := firstIndex(x)
        var e: T | Null := entryAt(idx)
        while e != None:
            if isEqual(e, x): return False  # already entered
            idx := nextIndex(idx)
            e := entryAt(idx)
        addEntryAt(idx, x)
        True  # first entry

    override def put(x: T): T =
        Stats.record(statsItem("put"))
        var idx := firstIndex(x)
        var e: T | Null := entryAt(idx)
        while e != None:
            if isEqual(e, x): return e
            idx := nextIndex(idx)
            e := entryAt(idx)
        addEntryAt(idx, x)

    override def +=(x: T): Unit = put(x)

    private def addOld(x: T) =
        Stats.record(statsItem("re-enter"))
        var idx := firstIndex(x)
        var e := entryAt(idx)
        while e != None:
            idx := nextIndex(idx)
            e := entryAt(idx)
        setEntry(idx, x)

    override def copyFrom(oldTable: Array[AnyRef | Null]): Unit =
        if isDense: Array.copy(oldTable, 0, table, 0, oldTable.length)
        else:
            var idx := 0
            while idx < oldTable.length:
                val e: T | Null = oldTable(idx).asInstanceOf[T | Null]
                if e != None: addOld(e)
                idx += 1
