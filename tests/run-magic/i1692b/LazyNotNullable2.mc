from scala.annotation import threadUnsafe

class LazyNotNullable2(x: String) extends Foo(x):
    @threadUnsafe lazy val y = x  # not nullable. Here x is super.x
