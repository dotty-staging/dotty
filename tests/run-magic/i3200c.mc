sealed trait X
case object Y extends X

object Test:
    def yIs1(proof: {Y}): Int = 1

    def test(x: X) =
        match x:
        case (y: {Y}): yIs1(y)

    def test2(x: X) =
        match x:
        case (yy: {Y}) as y:
            yIs1(y)
            yIs1(yy)

    def main(args: Array[String]): Unit =
        test(Y)

        val a: {Nil} =
            match (Vector(): Any):
            case (n: {Nil}):
                assert(False, "should not be reached")
                n
            case _: Nil
