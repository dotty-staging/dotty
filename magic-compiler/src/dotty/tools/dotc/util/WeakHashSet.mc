#[* Adapted from the original implementation of WeakHashSet in scala-reflect
]#
# package dotty.tools.dotc.util
from java.lang.ref import ReferenceQueue, WeakReference
from scala.annotation import constructorOnly, tailrec
from .dotty.tools import *

abstract class WeakHashSet[A <: AnyRef](initialCapacity: Int = 8, loadFactor: Double = 0.5) extends MutableSet[A]:
    """A HashSet where the elements are stored weakly. Elements in this set are eligible for GC if no other
       hard references are associated with them. Its primary use case is as a canonical reference
       identity holder (aka "hash-consing") via findEntryOrUpdate

       This Set implementation cannot hold null. Any attempt to put a null in it will result in a NullPointerException

       This set implementation is not in general thread safe without external concurrency control. However it behaves
       properly when GC concurrently collects elements in this set.
    """
    from .WeakHashSet import *
    type This = WeakHashSet[A]

    #[protected]# open val queue = new ReferenceQueue[A]
    """queue of Entries that hold elements scheduled for GC
       the removeStaleEntries() method works through the queue to remove
       stale entries from the table
    """

    #[protected]# var count := 0
    """the number of elements in this set"""

    private def computeCapacity =
        """from a specified initial capacity compute the capacity we'll use as being the next
           power of two equal to or greater than the specified initial capacity
        """
        if (initialCapacity < 0):
            raise new IllegalArgumentException("initial capacity cannot be less than 0")
        var candidate := 1
        while (candidate < initialCapacity): candidate *= 2
        candidate

    #[protected]# var table := new Array[Entry[A] | Null](computeCapacity)
    """the underlying table of entries which is an array of Entry linked lists"""

    #[protected]# var threshold := computeThreshold
    """the limit at which we'll increase the size of the hash table"""

    private def computeThreshold: Int = (table.size * loadFactor).ceil.toInt
    #[protected]# def hash(key: A): Int
    #[protected]# open def isEqual(x: A, y: A): Boolean = x.equals(y)

    #[protected]# open def index(x: Int): Int = x & (table.length - 1)
    """ Turn hashcode `x` into a table index"""

    private def remove(bucket: Int, prevEntry: Entry[A] | Null, entry: Entry[A]): Unit =
        """remove a single entry from a linked list in a given bucket"""
        Stats.record(statsItem("remove"))
        match prevEntry:
        case None: table(bucket) := entry.tail
        case _: prevEntry.tail := entry.tail
        count -= 1

    #[protected]# open def removeStaleEntries(): Unit =
        """remove entries associated with elements that have been gc'ed"""
        def poll(): Entry[A] | Null = queue.poll().asInstanceOf

        @tailrec def queueLoop(): Unit =
            stale = poll()
            if (stale != None):
                bucket = index(stale.hash)

                @tailrec def linkedListLoop(prevEntry: Entry[A] | Null, entry: Entry[A] | Null): Unit =
                    if entry != None:
                        if stale `eq` entry: remove(bucket, prevEntry, entry) else: linkedListLoop(entry, entry.tail)

                linkedListLoop(None, table(bucket))
                queueLoop()

        queueLoop()

    #[protected]# open def resize(): Unit =
        """Double the size of the internal table"""
        Stats.record(statsItem("resize"))
        oldTable = table
        table := new Array[Entry[A] | Null](oldTable.size * 2)
        threshold := computeThreshold

        @tailrec def tableLoop(oldBucket: Int): Unit =
            if (oldBucket < oldTable.size):
                @tailrec def linkedListLoop(entry: Entry[A] | Null): Unit =
                    match entry:
                    case None: ()
                    case _:
                        bucket = index(entry.hash)
                        oldNext = entry.tail
                        entry.tail := table(bucket)
                        table(bucket) := entry
                        linkedListLoop(oldNext)

                linkedListLoop(oldTable(oldBucket))
                tableLoop(oldBucket + 1)

        tableLoop(0)

    open def lookup(elem: A): A | Null =
        Stats.record(statsItem("lookup"))
        removeStaleEntries()
        h = hash(elem)
        bucket = index(h)

        @tailrec def linkedListLoop(entry: Entry[A] | Null): A | Null =
            match entry:
            case None: None
            case _:
                if entry.hash == h:
                    entryElem = entry.get
                    if entryElem != None and isEqual(elem, entryElem): entryElem else: linkedListLoop(entry.tail)
                else: linkedListLoop(entry.tail)

        linkedListLoop(table(bucket))

    #[protected]# open def addEntryAt(bucket: Int, elem: A, elemHash: Int, oldHead: Entry[A] | Null): A =
        Stats.record(statsItem("addEntryAt"))
        table(bucket) := new Entry(elem, elemHash, oldHead, queue)
        count += 1
        if (count > threshold): resize()
        elem

    open def put(elem: A): A =
        Stats.record(statsItem("put"))
        removeStaleEntries()
        h = hash(elem)
        bucket = index(h)
        oldHead = table(bucket)

        @tailrec def linkedListLoop(entry: Entry[A] | Null): A =
            match entry:
            case None: addEntryAt(bucket, elem, h, oldHead)
            case _:
                if entry.hash == h:
                    entryElem = entry.get
                    if entryElem != None and isEqual(elem, entryElem): entryElem else: linkedListLoop(entry.tail)
                else: linkedListLoop(entry.tail)

        linkedListLoop(oldHead)

    open def +=(elem: A): Unit = put(elem)

    open def -=(elem: A): Unit =
        Stats.record(statsItem("-="))
        removeStaleEntries()
        h = hash(elem)
        bucket = index(h)

        @tailrec def linkedListLoop(prevEntry: Entry[A] | Null, entry: Entry[A] | Null): Unit =
            if entry != None:
                if entry.hash == h:
                    entryElem = entry.get
                    if entryElem != None and isEqual(elem, entryElem): remove(bucket, prevEntry, entry)
                    else: linkedListLoop(entry, entry.tail)
                else: linkedListLoop(entry, entry.tail)

        linkedListLoop(None, table(bucket))

    open def clear(resetToInitial: Boolean): Unit =
        table := new Array[Entry[A] | Null](table.size)
        threshold := computeThreshold
        count := 0
        # drain the queue - doesn't do anything because we're throwing away all the values anyway
        @tailrec def queueLoop(): Unit = if (queue.poll() != None): queueLoop()
        queueLoop()

    open def size: Int =
        removeStaleEntries()
        count

    # Iterator over all the elements in this set in no particular order
    override open def iterator: Iterator[A] =
        removeStaleEntries()
        new collection.AbstractIterator[A]:
            private var currentBucket: Int := table.size
            """the bucket currently being examined. Initially it's set past the last bucket and will be decremented"""

            private var entry: Entry[A] | Null := None
            """the entry that was last examined"""

            private var lookaheadelement: A | Null := None
            """the element that will be the result of the next call to next()"""

            @tailrec def hasNext: Boolean =
                while (entry == None and currentBucket > 0):
                    currentBucket -= 1
                    entry := table(currentBucket)
                e = entry
                if (e == None): False
                else:
                    lookaheadelement := e.get
                    if lookaheadelement == None:
                        # element null means the weakref has been cleared since we last did a removeStaleEntries(), move to the next entry
                        entry := e.tail
                        hasNext
                    else: True

            def next(): A =
                if lookaheadelement == None: raise new IndexOutOfBoundsException("next on an empty iterator")
                else:
                    result = lookaheadelement.nn
                    lookaheadelement := None
                    entry := entry.nn.tail
                    result

    #[protected]# open def statsItem(op: String): String =
        prefix = "WeakHashSet."
        suffix = getClass.getSimpleName
        s"{prefix}{op} {suffix}"

    private[util] open class Diagnostics:
        """Diagnostic information about the internals of this set. Not normally
           needed by ordinary code, but may be useful for diagnosing performance problems
        """
        open def fullyValidate(): Unit =
            """Verify that the internal structure of this hash set is fully consistent.
               Throws an assertion error on any problem. In order for it to be reliable
               the entries must be stable. If any are garbage collected during validation
               then an assertion may inappropriately fire.
            """
            var computedCount := 0
            var bucket := 0
            while (bucket < table.size):
                var entry := table(bucket)
                while (entry != None):
                    assert(
                        entry.get != None,
                        s"{entry} had a null value indicated that gc activity was happening during diagnostic validation or that a null value was inserted"
                    )
                    computedCount += 1
                    cachedHash = entry.hash
                    realHash = hash(entry.get)
                    assert(
                        cachedHash == realHash,
                        s"for {entry} cached hash was {cachedHash} but should have been {realHash}"
                    )
                    computedBucket = index(realHash)
                    assert(
                        computedBucket == bucket,
                        s"for {entry} the computed bucket was {computedBucket} but should have been {bucket}"
                    )
                    entry := entry.tail
                bucket += 1
            assert(
                computedCount == count,
                s"The computed count was {computedCount} but should have been {count}"
            )

        open def dump: String = java.util.Arrays.toString(table.asInstanceOf[Array[AnyRef | Null]])
        """ Produces a diagnostic dump of the table that underlies this hash set."""

        open def collisionBucketsCount: Int =
            """Number of buckets that hold collisions. Useful for diagnosing performance issues."""
            (table `count` (entry => entry != None and entry.tail != None))

        open def fullBucketsCount: Int =
            """Number of buckets that are occupied in this hash table."""
            (table `count` (entry => entry != None))

        open def bucketsCount: Int = table.size
        """ Number of buckets in the table"""

    private[util] open def diagnostics: Diagnostics = new Diagnostics

object WeakHashSet:
    """Companion object for WeakHashSet"""
    open class Entry[A](@constructorOnly element: A, open val hash: Int, var tail: Entry[A] | Null, @constructorOnly queue: ReferenceQueue[A]) extends WeakReference[A](element, queue)
    """A single entry in a WeakHashSet. It's a WeakReference plus a cached hash code and
       a link to the next Entry in the same bucket
    """
