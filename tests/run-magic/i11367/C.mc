class C extends NoOuter:
    def foo =
        class D extends NoOuter:
            class E extends NoOuter

        class F extends NoOuter
        d = D()
        d.E()
        F()

    class G extends NoOuter
