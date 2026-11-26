class A:
    class X:
        def outer: {self[A]} = self[A]

class B extends A
class C extends A

object Test:
    def main(args: Array[String]): Unit =
        b0 = new B
        b1 = b0
        b2 = new B
        c0 = new C
        c1 = c0
        c2 = new C
        val b0x: (_: A).X = new b0.X

        pathTypeMatch =
            match b0x:
            case (_: c2.X): "c2.X"
            case (_: c1.X): "c1.x"
            case (_: c0.X): "c0.X"
            case (_: b2.X): "b2.X"
            case (_: b1.X): "b1.X"
            case (_: b0.X): "b0.X"
            case _: "ELSE"

        println(pathTypeMatch)

        projectionTypeMatch =
            match b0x:
            case (_: (_: C).X): "C#X"
            case (_: (_: B).X): "B#X"
            case (_: (_: A).X): "A#X"
            case _: "ELSE"

        println(projectionTypeMatch)

        failingTypeMatch =
            match b0x:
            case (cx: (_: C).X):
                val c: C = cx.outer
                c
            case _: "ELSE"

        println(failingTypeMatch)
