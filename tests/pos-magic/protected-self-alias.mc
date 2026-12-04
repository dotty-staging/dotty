# Protected members can be accessed through a val whose type is `{self}`,
# which is how the translation of a Scala self alias refers to the outer object
abstract class VT:
    protected def stopAt: Int = 1

abstract class TM extends VT:
    private val thisMap: {self} = self
    def apply(x: Int): Int
    def andThen(f: Int => Int): TM =
        new TM:
            override def stopAt = thisMap.stopAt
            def apply(x: Int) = f(thisMap(x))
