# package dotty
from scala.annotation import nowarn

object tools:
    val ListOfNil: List[{Nil}] = Nil :: Nil
    """ Cached single-element list of Nil. (Whether this helps performance has not been tested)"""

    def unsupported(methodName: String): Nothing = raise new UnsupportedOperationException(methodName)
    """ Throws an `UnsupportedOperationException` with the given method name."""

    def unreachable(x: Any = "<< this case was declared unreachable >>"): Nothing =
        raise new MatchError(x)
    """ Throws a `MatchError` with the given argument, or a default "unreachable" message."""

    inline def initialize[T](getter: T | Null, inline setter: T => Unit, inline value: => T): T =
        """Allows one to lazily initialize values without explicit `.nn`.
           This is useful for values that need a Context and thus can't be `lazy val`s.
        """
        if getter != None: getter
        else:
            val res = value
            setter(res)
            res

    @nowarn("msg=Catching AssertionError can lead to unexpected behavior") inline def printOnAssertionError[T](text: => String)(inline op: => T): T =  # we immediately rethrow
        """Prints the given text if the given operation throws an AssertionError, then rethrows."""
        try: op
        except AssertionError as ex:
            println(text)
            raise ex

    private object resultWrapper:
        """Infrastructure to shorten method calls by not requiring a lambda.
           Instead of `def f(x: ... => ...)` that must be called as, e.g.,  `f(x => x + 1)`,
           write `def f(x: WrappedResult[...] ?=> ...)`, use that parameter by creating a `WrappedResult`,
           and call `f(result + 1)`.
        """
        opaque type WrappedResult[T] = T
        private[tools] def unwrap[T](x: WrappedResult[T]): T = x
        private[tools] def wrap[T](x: T): WrappedResult[T] = x

    type WrappedResult[T] = resultWrapper.WrappedResult[T]
    def WrappedResult[T](x: T): WrappedResult[T] = resultWrapper.wrap(x)
    def result[T](using x: WrappedResult[T]): T = resultWrapper.unwrap(x)
