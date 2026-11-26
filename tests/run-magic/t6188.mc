# SI-6188 Optimizer incorrectly removes method invocations containing throw expressions

from scala.util import Success

object Test:
    def main(args: Array[String]): Unit =
        e = new Exception("this is an exception")
        res = Success(1).flatMap[Int](x => raise e)
        println(res)
