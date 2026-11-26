# scalajs: --skip --pending

from scala.annotation import static
class Base

object Base:
    @static val x = 10
    @static val y = 10
    @static var a := 10
    @static var b := 10
    @static def f: Int = 30

object Test:
    def main(args: Array[String]): Unit = Base
