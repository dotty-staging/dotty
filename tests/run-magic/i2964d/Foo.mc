class Foo:
    def foo: Unit =
        object Inner:
            println(self.getClass)

        Inner
