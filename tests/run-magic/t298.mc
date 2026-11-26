object Test extends App:
    witness def anyList[T]: List[T] = Nil
    witness def intList: List[Int] = 42 :: 24 :: Nil
    def foo[T](using x: T) = x
    val s = foo[List[Int]]
    println(s)  # correct - prints "List(42, 24)"
    witness def tupleList[T](using t: List[T]): List[(T, T)] = t.map(x => (x, x))
    val t = foo[List[Tuple2[Int, Int]]]
    println(t)  # incorrect - prints "List()"
