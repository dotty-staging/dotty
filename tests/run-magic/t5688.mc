object Test extends App:
    trait T
    trait TA
    trait TB
    class A extends T, TA
    class B extends T, TB
    class AB extends T, TA, TB
    # Matching on _: TA with TB

    val li: Vector[T] = Vector(new A, new B, new AB)

    val matched =
        li.traverse: l =>
            yield:
                match l:
                case (_: (TA & TB)): "tab"
                case (_: TA): "ta"
                case (_: TB): "tb"

    println(matched)
