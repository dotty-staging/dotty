from scala.annotation import tailrec

class A:
    @tailrec def g(n: Int): Int =  # error
        if n == 0: 0 else: g(n - 1)

    @tailrec open def h(n: Int): Int =  # error
        if n == 0: 0 else: h(n - 1)

class B extends A:
    override def g(n: Int): Int = n
