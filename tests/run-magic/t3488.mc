object Test extends App:
    def foo(p: => Unit)(x: Int = 0) = x
    println:
        foo:
            val List(*_) = List(0)
            1
        .apply()
    println:
        foo:
            val List(*_) = List(0)
            1
        .apply(1)
