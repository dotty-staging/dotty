trait A[T]:
    def f: T

trait B[T: A]:
    println(summon[A[T]].f)

trait C[T: A] extends B[T]

witness object a1 extends A[Int]:
    def f = 1

class D extends C[Int]:
    witness object a2 extends A[Int]:
        def f = 2

@main def Test = D()
