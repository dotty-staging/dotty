#> using options -language:experimental.inlineTraits
object simpleGrandParent:
    inline trait SimpleGrandParent[T]:
        def foo(): Int = 0
        def foooo(): T = ???

    inline trait SimpleParent[T, U](x: T, z: U) extends SimpleGrandParent[U]:
        def bar(a: T) = (a, x)

    class SimpleC extends SimpleParent("Hello", 1234)

object grandParentWithArgs:
    inline trait GrandParent[T](val x: T, val y: T):
        def foo(): T = x
        def foooo(): T = y

    inline trait Parent[T, U](w: T, z: U) extends GrandParent[U]:
        def bar(a: T) = (a, w, y)

    class C extends Parent("Hello", 1234), GrandParent(5678, 9)

@main def Test =
    from .simpleGrandParent import SimpleC
    from .grandParentWithArgs import C
    simpleC = SimpleC()
    println(simpleC.foo())
    println(simpleC.bar("Test SimpleC"))
    println()
    c = C()
    println(c.foo())
    println(c.bar("Test C"))
    println(c.x)
