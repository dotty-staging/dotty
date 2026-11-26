object Test:
    class A[T]:
        val op = None

    class B extends A[Any]
    class C extends B

    def f(o: AnyRef) =
        match o:
        case (a: A[_]) if (a.op != None): "with op"
        case (c: C): "C"
        case (b: B): "B"

    def main(args: Array[String]) = assert("C" == f(new C))
