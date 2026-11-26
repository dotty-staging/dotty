from scala.annotation import threadUnsafe
class InitError extends Exception

class LazyThreadUnsafe(x: Int):
    private var init := False

    @threadUnsafe lazy val value =
        if (not init):
            init := True
            raise new InitError
        x

class Lazy(x: Int):
    private var init := False

    lazy val value =
        if (not init):
            init := True
            raise new InitError
        x

object Test:
    def tryTwice(x: => Int): Int =
        try:
            x
            assert(False)
            0
        except InitError: x

    def lazyInMethod(x: Int) =
        var init := False

        lazy val value =
            if (not init):
                init := True
                raise new InitError
            x

        tryTwice(value)

    def main(args: Array[String]) =
        v = 42
        l0 = new LazyThreadUnsafe(v)
        l1 = new Lazy(v)
        assert(tryTwice(l0.value) == v)
        assert(tryTwice(l1.value) == v)
        assert(lazyInMethod(v) == v)
