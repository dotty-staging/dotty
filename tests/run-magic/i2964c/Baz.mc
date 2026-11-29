class Baz:
    def baz: Unit =
        class Inner:
            println(self.getClass)

        new Inner
