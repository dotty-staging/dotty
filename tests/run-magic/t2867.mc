object Test:
    case class A(l: *List[?])

    def main(args: Array[String]): Unit =
        xs1 = List(1, 2, 3)
        """ Kind of sneaking a slightly different test in here as well as
            testing 2867.  How subversive.
        """

        xs2 = List(1.0, 2.0, 3.0)
        xs3 = List[Any]((1.0: Float), (2.0: Float), (3.0: Float))
        xs4 = List[Byte](1, 2, 3)
        assert(A(List(xs1, xs2)) == A(List(xs3, xs4)))
