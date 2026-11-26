class Suba[@specialized(Int) B](val data: Array[B]):
    assert(data != None)

object Test:
    def main(args: Array[String]): Unit = new Suba[Int](Array(0))
