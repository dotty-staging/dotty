from scala.util import boundary
from .boundary import `break`

object breakOpt:
    var zero := 0

    def test1(x: Int): Int =
        boundary:
            if x < 0: `break`(zero)
            x

    def test2(xx: Int, xs: List[Int]): Int =
        boundary:
            if xx < 0: `break`(zero)
            xs.map: y =>
                if y < 0: `break`(zero)
                y
            xx + xs.sum

    def test3(xx: Int, xs: List[Int]): Int =
        def cond[T](p: Boolean, x: => T, y: => T): T = if p: x else: y
        boundary:
            cond(True, local:
                if xx < 0: `break`(zero)
                xx
            , xx)

    def test3a(xx: Int, xs: List[Int]): Int =
        inline def cond[T](p: Boolean, inline x: T, y: => T): T = if p: x else: y
        boundary:
            cond(True, local:
                if xx < 0: `break`(zero)
                xx
            , xx)

    def test4(x: Int): Int =
        boundary:
            try:
                if x < 0: `break`(zero)
                boundary:
                    if x == 0: `break`(-1)
                    x
            finally: println("done")

    def test5(x: Int): Int =
        boundary: lab1 ?=>
            if x < 0: `break`(zero)
            boundary:
                if x == 0: `break`(-1)
                if x > 0: `break`(+1)(using lab1)
                x

    def test6(x0: Int): Int =
        var x := x0
        var y := x
        boundary:
            while True:
                y := y * x
                x -= 1
                if x == 0: `break`()
        y

    def test7(x0: Int): Option[Int] =
        result = boundary(Some(1 + (if x0 < 0: `break`(`None`) else: x0)))  # no jump possible, since stacksize changes and no direct RETURN
        result.map(_ + 10)

    def test8(x0: Int): Option[Int] =
        boundary:
            lazy val x = if x0 < 0: `break`(`None`) else: x0 + 1  # no jump possible, since ultimately in a different method
            Some(x)

    def test9(x0: Int): Option[Int] =
        boundary:
            def x = if x0 < 0: `break`(`None`) else: x0 + 1  # no jump possible, since in a different method
            Some(x)

@main def Test =
    from .breakOpt import *
    assert(test1(0) == 0)
    assert(test1(-1) == 0)
    assert(test2(1, List(1, 2, 3)) == 7)
    assert(test2(-1, List(1, 2, 3)) == 0)
    assert(test2(1, List(1, -2, 3)) == 0)
    test4(1)
    test4(-1)
    assert(test5(2) == 1)
    assert(test6(3) == 18)
    assert(test7(3) == Some(14))
    assert(test7(-3) == `None`)
    assert(test8(3) == Some(4))
    assert(test8(-3) == `None`)
    assert(test9(3) == Some(4))
    assert(test9(-3) == `None`)
