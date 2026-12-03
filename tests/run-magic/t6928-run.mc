abstract class A(val someAs: *A):
    override def toString = someAs.length + " As"

object B extends A(None, None, None)

object Test:
    def main(args: Array[String]): Unit = println(B)
