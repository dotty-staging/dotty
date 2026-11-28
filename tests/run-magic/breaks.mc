from scala.util import boundary
from .boundary import `break`
from .collection.mutable import ListBuffer

object Test:
    def has(xs: List[Int], elem: Int) =
        boundary:
            for x in xs: if x == elem: `break`(True)
            False

    def takeUntil(xs: List[Int], elem: Int) =
        boundary:
            var buf := new ListBuffer[Int]
            xs.traverse: x =>
                yield:
                    if x == elem: `break`(buf.toList)
                    buf += x
                    x

    trait Animal
    object Dog extends Animal
    object Cat extends Animal

    def animal(arg: Int): Animal =
        boundary:
            if arg < 0: `break`(Dog)
            Cat

    def main(arg: Array[String]): Unit =
        assert(has(1 :: 2 :: Nil, 1))
        assert(has(1 :: 2 :: Nil, 2))
        assert(not has(1 :: 2 :: Nil, 3))
        assert(animal(1) == Cat)
        assert(animal(-1) == Dog)
        assert(has(List(1, 2, 3), 2))
        assert(takeUntil(List(1, 2, 3), 3) == List(1, 2))
