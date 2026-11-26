trait Foo extends reflect.Selectable

@main def Test: Unit =
    f =
        new Foo:
            var i: Int := 0

    f.i := 1
