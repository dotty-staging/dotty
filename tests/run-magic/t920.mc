object Test:
    trait A

    trait Foo0:
        def foo: A

    trait Baz extends Foo0

    trait B extends A:
        def initialize =
            trait Foo extends Test.Foo0:
                def foo: {self[B]} = self[B]

            class baz extends Baz, Foo:
                override def toString = "baz"

            Console.println(new baz)

    object bb extends B
    def main(args: Array[String]): Unit = bb.initialize
