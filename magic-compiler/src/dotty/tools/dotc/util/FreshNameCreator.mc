# package dotty.tools
# package dotc
# package util
from scala.collection import mutable
from .core.Names import TermName
from .core.NameKinds import UniqueNameKind
from .core.StdNames import str

abstract class FreshNameCreator:
    def newName(prefix: TermName, unique: UniqueNameKind): TermName

object FreshNameCreator:
    open class Default extends FreshNameCreator:
        #[protected]# var counter: Int := 0
        #[protected]# open val counters: mutable.Map[String, Int] = mutable.Map.empty.withDefaultValue(0)

        open def newName(prefix: TermName, unique: UniqueNameKind): TermName =
            """Create a fresh name with the given prefix. It is guaranteed
               that the returned name has never been returned by a previous
               call to this function (provided the prefix does not end in a digit).
            """
            key = str.sanitize(prefix.toString) + unique.separator
            counters(key) += 1
            prefix.derived(unique.NumberedInfo(counters(key)))
