from scala.reflect.Selectable import reflectiveSelectable

type T = {_: AnyRef with:
    val a: Int
    def a_=(x: Int): Unit
}

@main def Test() =
    val x: T =
        new AnyRef:
            var a := 10
        .asInstanceOf[T]

    assert(x.a == 10)
    x.a := 11
    assert(x.a == 11)
