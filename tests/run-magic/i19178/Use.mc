@main def Test =
    from scala.util import Try
    println(Try(Foo.fromOrdinal(3)))
    println(Try(Foo.valueOf("Bar")))
    println(Try(bar.Bar.fromOrdinal(4)))
    println(Try(bar.Bar.valueOf("Baz")))
