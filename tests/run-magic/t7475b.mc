trait A:
    private val x = 1

trait B:
    val x = 2

trait C:
    val x: Int

trait C1 extends B, A:
    println(x)

trait C2 extends A, B:
    println(x)

trait C3 extends C, B:
    println(x)

trait C4 extends B, C:
    println(x)

object Test:
    def main(args: Array[String]): Unit =
        new C1:
            pass
        new C2:
            pass
        new C3:
            pass
        new C4:
            pass
