class A
class B[T](x: T)
case class C(a: A, b: B[?])
case class D(a: A, b: *B[?])
case class E(c: Class[?])

object Test extends App:
    def f1(c: C) =
        match c:
        case C(a, b): ()

    def f2(d: D) =
        match d:
        case D(a, b1, b2): ()

    def f3(e: E) =
        match e:
        case E(c): ()

    f1(C(new A, new B(1)))
    f2(D(new A, new B(1), new B(2)))
    f3(E(classOf[E]))
