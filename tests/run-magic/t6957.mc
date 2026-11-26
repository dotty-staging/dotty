object Test:
    def main(args: Array[String]): Unit =
        class Foo
        class Parent(f: Foo)

        class Child extends Parent(local:
            x =
                new Foo:
                    pass

            x
        )

        new Child
