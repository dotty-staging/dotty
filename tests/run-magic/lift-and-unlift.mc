from .Function import unlift

object Test:
    def evens1(x: Int) = if (x % 2 == 0): Some(x) else: `None`

    val evens2: PartialFunction[Int, Int] =
        case x if x % 2 == 0: x

    def main(args: Array[String]): Unit =
        f1 = evens1
        f2 = evens2.lift
        assert(1 `to` 10 `forall` (x => f1(x) == f2(x)))
        f3 = unlift(f1)
        f4 = unlift(f2)
        assert:
            1 `to` 10 `forall` (x => if (not f3.isDefinedAt(x)): not f4.isDefinedAt(x) else: f3(x) == f4(x))
        assert(f1 `eq` f3.lift)
        assert(f4 `eq` unlift(f2))
        assert(f4 `eq` evens2)
