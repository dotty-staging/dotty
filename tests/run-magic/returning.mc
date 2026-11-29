from scala.util.control import ControlThrowable

object NonLocalReturns:
    class ReturnThrowable[T] extends ControlThrowable:
        private var myResult: T := compiletime.uninitialized

        def throwReturn(result: T): Nothing =
            myResult := result
            raise self

        def result: T = myResult

    def throwReturn[T](result: T)(using returner: ReturnThrowable[T]): Nothing =
        returner.throwReturn(result)

    def returning[T](op: ReturnThrowable[T] ?=> T): T =
        returner = new ReturnThrowable[T]
        try: op(using returner)
        except ReturnThrowable[?] as ex: if (ex `eq` returner): ex.result.asInstanceOf[T] else: raise ex

object Test extends App:
    from .NonLocalReturns import *
    from scala.collection.mutable import ListBuffer

    def has(xs: List[Int], elem: Int) =
        returning:
            for x in xs: if (x == elem): throwReturn(True)
            False

    def takeUntil(xs: List[Int], elem: Int) =
        returning:
            var buf := new ListBuffer[Int]
            xs.traverse: x =>
                yield:
                    if (x == elem): throwReturn(buf.toList)
                    buf += x
                    x

    assert(has(List(1, 2, 3), 2))
    assert(takeUntil(List(1, 2, 3), 3) == List(1, 2))
