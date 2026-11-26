trait Eq[T]:
    def eq(a: T, b: T): Boolean

object Eq:
    witness object int extends Eq[Int]:
        def eq(a: Int, b: Int) = a == b

object Test:
    def f[T](a: T, b: T)(using T: Eq[T]) = T.eq(a, b)
    def main(args: Array[String]) = assert(not f(1, 2))
