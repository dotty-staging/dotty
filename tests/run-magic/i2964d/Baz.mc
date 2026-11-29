class Baz:
    def baz: Unit =
        object Inner:
            println(self.getClass)

        Inner
