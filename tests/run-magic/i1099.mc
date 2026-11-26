from scala.reflect import ClassTag

object Test:
    def foo[T: ClassTag](x: Any) =
        match x:
        case (t: T): True
        case _: False

    # This is what `foo` expands to
    def foo2[T](x: Any)(using ev: ClassTag[T]) =
        match x:
        case ev(_) as t: True
        case _: False

    def main(args: Array[String]): Unit =
        assert(foo[String]("a"))
        assert(not foo[String](new Integer(1)))
        assert(foo[Int](1))
        assert(not foo[Int](True))
        assert(foo2[String]("a"))
        assert(not foo2[String](new Integer(1)))
        assert(foo2[Int](1))
        assert(not foo2[Int](True))
