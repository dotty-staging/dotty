# The operand of an infix operation is always a single argument. A tuple
# operand is passed as a tuple, even if the operator has other alternatives
# with several parameters, as `+=` on mutable maps has.
from scala.collection import mutable

class C:
    def add(p: (Int, Int)): Int = p._1 + p._2
    def two(a: Int, b: Int): Int = a * b

@main def Test =
    m = mutable.Map[Int, Int]()
    m += (3, 4)
    assert(m == Map((3, 4)))
    c = C()
    assert(c `add` (1, 2) == 3)
    assert(c.two(2, 3) == 6)
    assert(c.add(1, 2) == 3)  # a call still tuples its arguments
    xs = (1, 2) :: Nil
    assert(xs == List((1, 2)))
