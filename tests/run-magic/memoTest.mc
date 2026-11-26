object Test extends App:
    var opCache: Int | Null := None

    def foo(x: Int) =
        if (opCache == None): opCache := x
        opCache.asInstanceOf[Int] + 1

    assert(foo(1) + foo(2) == 4)
