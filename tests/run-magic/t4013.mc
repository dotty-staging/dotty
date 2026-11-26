trait Base[B]:
    def data: AnyRef

class Suba[@specialized B](override val data: Array[B]) extends Base[B]:
    assert(data != None)

class Subopt[@specialized B](override val data: Option[B]) extends Base[B]:
    assert(data != None)

object Test:
    def main(args: Array[String]): Unit =
        ss = new Suba[String](Array(""))
        si = new Suba[Int](Array(0))
        new Subopt[Int](Some(0))
