# package dotty.tools
# package dotc.util
from scala.compiletime import uninitialized

object GenericHashMap:
    inline val DenseLimit = 8
    """ The number of elements up to which dense packing is used.
        If the number of elements reaches `DenseLimit` a hash table is used instead
    """

abstract class GenericHashMap[Key, Value](initialCapacity: Int, capacityMultiple: Int) extends ReadOnlyMap[Key, Value]:
    """ A hash table using open hashing with linear scan which is also very space efficient
        at small sizes. The implementations of `hash` and `isEqual` are left open. They have
        to be provided by subclasses.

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
    from .GenericHashMap import DenseLimit
    #[protected]# var used: Int := uninitialized
    #[protected]# var limit: Int := uninitialized
    #[protected]# var table: Array[AnyRef | Null] := uninitialized
    clear()

    private def allocate(capacity: Int) =
        table := new Array[AnyRef | Null](capacity * 2)
        limit := if capacity <= DenseLimit: capacity - 1 else: capacity / capacityMultiple

    private def roundToPower(n: Int) =
        if n < 4: 4
        else if Integer.bitCount(n) == 1: n
        else: 1 << (32 - Integer.numberOfLeadingZeros(n))

    open def clear(resetToInitial: Boolean = True): Unit =
        """ Remove all bindings from this map.

           @param resetToInitial If true, set back to initial configuration, which includes
                                 reallocating tables.
        """
        used := 0
        if resetToInitial: allocate(roundToPower(initialCapacity)) else: java.util.Arrays.fill(table, None)

    open def size: Int = used
    """ The number of elements in the set"""

    #[protected]# open def isDense = limit < DenseLimit

    #[protected]# def hash(x: Key): Int
    """ Hashcode, to be implemented in subclass"""

    #[protected]# def isEqual(x: Key, y: Key): Boolean
    """ Equality, to be implemented in subclass"""

    private def index(x: Int): Int = x & (table.length - 2)
    """ Turn successor index or hash code `x` into a table index"""

    private def firstIndex(key: Key) = if isDense: 0 else: index(hash(key))

    private def nextIndex(idx: Int) =
        Stats.record(statsItem("miss"))
        index(idx + 2)

    private def keyAt(idx: Int): Key = table(idx).asInstanceOf[Key]
    private def valueAt(idx: Int): Value = table(idx + 1).asInstanceOf[Value]
    private def setKey(idx: Int, key: Key) = table(idx) := key.asInstanceOf[AnyRef]
    private def setValue(idx: Int, value: Value) = table(idx + 1) := value.asInstanceOf[AnyRef]

    open def lookup(key: Key): Value | Null =
        Stats.record(statsItem("lookup"))
        var idx := firstIndex(key)
        var k := keyAt(idx)
        while k != None:
            if isEqual(k, key): return valueAt(idx)
            idx := nextIndex(idx)
            k := keyAt(idx)
        None

    open def update(key: Key, value: Value): Unit =
        Stats.record(statsItem("update"))
        var idx := firstIndex(key)
        var k := keyAt(idx)
        while k != None:
            if isEqual(k, key):
                setValue(idx, value)
                return
            idx := nextIndex(idx)
            k := keyAt(idx)
        setKey(idx, key)
        setValue(idx, value)
        used += 1
        if used > limit: growTable()

    open def remove(key: Key): Value | Null =
        Stats.record(statsItem("remove"))
        var idx := firstIndex(key)
        var k := keyAt(idx)
        while k != None:
            if isEqual(k, key):
                result = valueAt(idx)
                var hole := idx
                while:
                    idx := nextIndex(idx)
                    k := keyAt(idx)
                    k != None
                :
                    eidx = index(hash(k))
                    # entry `e` at `idx` can move unless `index(hash(e))` is in
                    # the (ring-)interval [hole + 2 .. idx]
                    if isDense or index(eidx - (hole + 2)) > index(idx - (hole + 2)):
                        setKey(hole, k)
                        setValue(hole, valueAt(idx))
                        hole := idx
                table(hole) := None
                used -= 1
                return result
            idx := nextIndex(idx)
            k := keyAt(idx)
        None

    open def getOrElseUpdate(key: Key, value: => Value): Value =
        # created by blending lookup and update, avoid having to recompute hash and probe
        Stats.record(statsItem("lookup-or-update"))
        var idx := firstIndex(key)
        var k := keyAt(idx)
        while k != None:
            if isEqual(k, key): return valueAt(idx)
            idx := nextIndex(idx)
            k := keyAt(idx)
        v = value
        setKey(idx, key)
        setValue(idx, v)
        used += 1
        if used > limit: growTable()
        v

    private def addOld(key: Key, value: Value): Unit =
        Stats.record(statsItem("re-enter"))
        var idx := firstIndex(key)
        var k := keyAt(idx)
        while k != None:
            idx := nextIndex(idx)
            k := keyAt(idx)
        setKey(idx, key)
        setValue(idx, value)

    open def copyFrom(oldTable: Array[AnyRef | Null]): Unit =
        if isDense: Array.copy(oldTable, 0, table, 0, oldTable.length)
        else:
            var idx := 0
            while idx < oldTable.length:
                key = oldTable(idx)
                if key != None: addOld(key.asInstanceOf[Key], oldTable(idx + 1).asInstanceOf[Value])
                idx += 2

    #[protected]# open def growTable(): Unit =
        oldTable = table

        newLength =
            if table.length == DenseLimit * 2: table.length * roundToPower(capacityMultiple) else: table.length

        allocate(newLength)
        copyFrom(oldTable)

    private abstract class EntryIterator[T] extends Iterator[T]:
        def entry(idx: Int): T
        private var idx := 0

        def hasNext =
            while idx < table.length and table(idx) == None: idx += 2
            idx < table.length

        def next() =
            require(hasNext)
            try: entry(idx)
            finally: idx += 2

    open def iterator: Iterator[(Key, Value)] =
        new EntryIterator:
            def entry(idx: Int) = (keyAt(idx), valueAt(idx))

    open def keysIterator: Iterator[Key] =
        new EntryIterator:
            def entry(idx: Int) = keyAt(idx)

    open def valuesIterator: Iterator[Value] =
        new EntryIterator:
            def entry(idx: Int) = valueAt(idx)

    override open def toString: String =
        iterator.map((k, v) => s"{k} -> {v}").mkString("HashMap(", ", ", ")")

    #[protected]# open def statsItem(op: String) =
        prefix = if isDense: "HashMap(dense)." else: "HashMap."
        suffix = getClass.getSimpleName
        s"{prefix}{op} {suffix}"

    open def -=(k: Key): {self} =
        remove(k)
        self
end GenericHashMap
