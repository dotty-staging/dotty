# package dotty.tools
# package dotc.util
abstract class ReadOnlyMap[Key, Value]:
    """ A class for the reading part of mutable or immutable maps."""
    def lookup(x: Key): Value | Null
    def size: Int
    def iterator: Iterator[(Key, Value)]
    def keysIterator: Iterator[Key]
    def valuesIterator: Iterator[Value]
    open def isEmpty: Boolean = size == 0

    open def get(key: Key): Option[Value] =
        match lookup(key):
        case None: `None`
        case v: Some(v)

    open def getOrElse(key: Key, value: => Value) =
        match lookup(key):
        case None: value
        case v: v

    open def contains(key: Key): Boolean = lookup(key) != None

    open def apply(key: Key): Value =
        match lookup(key):
        case None: raise new NoSuchElementException(s"{key}")
        case v: v

    open def toArray: Array[(Key, Value)] =
        result = new Array[(Key, Value)](size)
        var idx := 0
        for pair in iterator:
            result(idx) := pair
            idx += 1
        result

    open def toSeq: Seq[(Key, Value)] = toArray.toSeq
