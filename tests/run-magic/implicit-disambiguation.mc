abstract class A:
    def show: String

class B extends A:
    def show = "B"

class C extends A:
    def show = "C"

object M:
    def f(using B, C): String =
        witness val a: A = summon[B]
        summon[A].show

object Test extends App:
    witness object b extends B()
    witness object c extends C()
    println(M.f)
