# package dotty.tools.dotc.util
abstract class MutableSet[T]:
    """ A common class for lightweight mutable sets."""
    def lookup(x: T): T | Null
    """ The entry in the set such that `isEqual(x, entry)`, or else `null`."""

    def size: Int
    def iterator: Iterator[T]

    def +=(x: T): Unit
    """ Add element `x` to the set"""

    open def add(x: T): Boolean =
        """ attempts to put `x` in the Set, if it was not entered before, return true, else return false.
            Overridden in GenericHashSet.
        """
        if lookup(x) == None:
            self += x
            True
        else: False

    def put(x: T): T
    """ Like `+=` but return existing element equal to `x` of it exists,
        `x` itself otherwise.
    """

    def -=(x: T): Unit
    """ Remove element `x` from the set"""

    def clear(resetToInitial: Boolean = True): Unit
    """ Remove all elements from this set.
        @param resetToInitial If true, set back to initial configuration, which includes
                              reallocating tables.
    """

    open def ++=(xs: IterableOnce[T]): Unit = xs.iterator.foreach(self += _)
    open def --=(xs: IterableOnce[T]): Unit = xs.iterator.foreach(self -= _)
    open def contains(x: T): Boolean = lookup(x) != None
    open def foreach[U](f: T => U): Unit = iterator.foreach(f)
    open def toList: List[T] = iterator.toList
    open def isEmpty = size == 0
