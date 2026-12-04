# package dotty.tools.dotc.util
from scala.compiletime import uninitialized

object GenericHashSet:
    inline val DenseLimit = 8
    """ The number of elements up to which dense packing is used.
        If the number of elements reaches `DenseLimit` a hash table is used instead
    """

abstract class GenericHashSet[T](initialCapacity: Int = 8, capacityMultiple: Int = 2) extends MutableSet[T]:
    """ A hash set that allows some privileged protected access to its internals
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
    from .GenericHashSet import DenseLimit
    #[protected]# var used: Int := uninitialized
    #[protected]# var limit: Int := uninitialized
    #[protected]# var table: Array[AnyRef | Null] := uninitialized
    clear()

    private def allocate(capacity: Int) =
        table := new Array[AnyRef | Null](capacity)
        limit := if capacity <= DenseLimit: capacity - 1 else: capacity / capacityMultiple

    private def roundToPower(n: Int) = if n < 4: 4 else: 1 << (32 - Integer.numberOfLeadingZeros(n - 1))

    open def clear(resetToInitial: Boolean): Unit =
        used := 0
        if resetToInitial: allocate(roundToPower(initialCapacity)) else: java.util.Arrays.fill(table, None)

    open def size: Int = used
    """ The number of elements in the set"""

    #[protected]# open def isDense = limit < DenseLimit

    #[protected]# def hash(key: T): Int
    """ Hashcode, to be implemented in subclass"""

    #[protected]# def isEqual(x: T, y: T): Boolean
    """ Equality, to be implemented in subclass"""

    private def index(x: Int): Int = x & (table.length - 1)
    """ Turn hashcode `x` into a table index"""

    #[protected]# open def currentTable: Array[AnyRef | Null] = table
    private def firstIndex(x: T) = if isDense: 0 else: index(hash(x))

    private def nextIndex(idx: Int) =
        Stats.record(statsItem("miss"))
        index(idx + 1)

    private def entryAt(idx: Int): T | Null = table(idx).asInstanceOf[T | Null]
    private def setEntry(idx: Int, x: T) = table(idx) := x.asInstanceOf[AnyRef | Null]

    open def lookup(x: T): T | Null =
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

    override open def add(x: T): Boolean =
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

    open def put(x: T): T =
        Stats.record(statsItem("put"))
        var idx := firstIndex(x)
        var e: T | Null := entryAt(idx)
        while e != None:
            if isEqual(e, x): return e
            idx := nextIndex(idx)
            e := entryAt(idx)
        addEntryAt(idx, x)

    open def +=(x: T): Unit = put(x)

    open def remove(x: T): Boolean =
        Stats.record(statsItem("remove"))
        var idx := firstIndex(x)
        var e: T | Null := entryAt(idx)
        while e != None:
            if isEqual(e, x):
                var hole := idx
                while:
                    idx := nextIndex(idx)
                    e := entryAt(idx)
                    e != None
                :
                    eidx = index(hash(e))
                    # entry `e` at `idx` can move unless `index(hash(e))` is in
                    # the (ring-)interval [hole + 1 .. idx]
                    if isDense or index(eidx - (hole + 1)) > index(idx - (hole + 1)):
                        setEntry(hole, e)
                        hole := idx
                table(hole) := None
                used -= 1
                return True
            idx := nextIndex(idx)
            e := entryAt(idx)
        False

    open def -=(x: T): Unit = remove(x)

    private def addOld(x: T) =
        Stats.record(statsItem("re-enter"))
        var idx := firstIndex(x)
        var e := entryAt(idx)
        while e != None:
            idx := nextIndex(idx)
            e := entryAt(idx)
        setEntry(idx, x)

    open def copyFrom(oldTable: Array[AnyRef | Null]): Unit =
        if isDense: Array.copy(oldTable, 0, table, 0, oldTable.length)
        else:
            var idx := 0
            while idx < oldTable.length:
                val e: T | Null = oldTable(idx).asInstanceOf[T | Null]
                if e != None: addOld(e)
                idx += 1

    #[protected]# open def growTable(): Unit =
        oldTable = table

        newLength =
            if oldTable.length == DenseLimit: DenseLimit * 2 * roundToPower(capacityMultiple)
            else: table.length * 2

        allocate(newLength)
        copyFrom(oldTable)

    abstract class EntryIterator extends Iterator[T]:
        def entry(idx: Int): T | Null
        private var idx := 0

        open def hasNext =
            while idx < table.length and table(idx) == None: idx += 1
            idx < table.length

        open def next() =
            require(hasNext)
            match entry(idx):
            case None: raise new NoSuchElementException
            case e:
                idx += 1
                e

    open def iterator: Iterator[T] =
        new EntryIterator():
            def entry(idx: Int) = entryAt(idx)

    override open def toString: String = iterator.mkString("HashSet(", ", ", ")")

    #[protected]# open def statsItem(op: String) =
        prefix = if isDense: "HashSet(dense)." else: "HashSet."
        suffix = getClass.getSimpleName
        s"{prefix}{op} {suffix}"
