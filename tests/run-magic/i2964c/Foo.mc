class Foo:
    def foo: Unit =
        class Inner:
            println(self.getClass)

        new Inner
