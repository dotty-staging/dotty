class Bar:
    def bar: Unit =
        class Inner:
            println(self.getClass)

        new Inner

    def bar2: Unit =
        class Inner:
            println(self.getClass)

        new Inner
