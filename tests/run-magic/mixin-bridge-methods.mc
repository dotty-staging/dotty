# scalajs: --skip

trait Foo:
    def getFoo() = "foo"

class Sub extends Foo:
    def getBar() = "bar"

object Test:
    def main(args: Array[String]): Unit =
        ms = classOf[Sub].getDeclaredMethods
        assert(ms `forall` (x => not x.isBridge), ms `mkString` " ")
