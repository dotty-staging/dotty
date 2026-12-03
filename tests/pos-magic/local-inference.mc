# `local(e)` is typed as `e`, so that the result type of a lambda argument
# propagates to the enclosing call.

def test(xs: List[Int]): List[String] =
    a =
        xs `map` local:
            _.toString
    b = xs.map(local(x => x.toString + "!"))
    n = local:
        y = 1
        y + 1
    a ++ b ++ List(n.toString)

def nested(xss: List[List[Int]]): List[List[String]] =
    a =
        xss `map` local:
            xs =>
                xs `map` local:
                    x => x.toString
    a

# A user-defined `local` is called as usual
def shadow(xs: List[Int]): List[Int] =
    def local(f: Int => Int): Int => Int = x => f(x) * 2
    xs.map(local(_ + 1))
