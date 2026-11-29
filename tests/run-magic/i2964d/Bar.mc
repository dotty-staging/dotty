class Bar:
    def bar: Unit =
        object Inner:
            println(self.getClass)

        Inner

    def bar2: Unit =
        object Inner:
            println(self.getClass)

        Inner
