# `traverse` on zipped collections builds its result like the first collection

def f(xs: List[Int], ys: List[String]): List[String] =
    zs = xs.lazyZip(ys).traverse:
        case (x, s):
            if x > 0:
                yield:
                    t = s * x
                    t
    zs

def g(xs: Vector[Int], ys: List[String]): Vector[Int] =
    xs.lazyZip(ys).traverse: (x, s) =>
        yield: x + s.length

def h(xs: List[Int]): List[Int] =
    xs.traverse: x =>
        yield: x
