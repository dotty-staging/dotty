@main def Test =
    x =
        class C extends reflect.Selectable:
            def name: String = "hello"

        new C

    y =
        new reflect.Selectable:
            def name: String = "hello"

    assert(x.name == "hello")
    assert(y.name == "hello")
