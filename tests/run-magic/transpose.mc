object Test:
    def wrap[T >: Null](body: => T) =
        try: body
        except IllegalArgumentException: None

    def main(args: Array[String]): Unit =
        assert(wrap(Nil.transpose) == Nil)
        assert(wrap(List(List(1, 2), List(1)).transpose) == None)
        assert(wrap(List(List(1), List(1, 2)).transpose) == None)
        assert(wrap(List(List(1, 2), List(1, 2)).transpose) == List(List(1, 1), List(2, 2)))
