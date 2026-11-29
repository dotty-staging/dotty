class LazyNotNullable2(x: String) extends Foo(x):
    lazy val y = x  # not nullable. Here x is super.x
