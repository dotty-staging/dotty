trait T:
    witness def x: Int
    witness def y(using Int): String
    witness def z[T](using T): Seq[T]

object Test extends T, App:
    witness val x: Int = 22
    override witness def y(using Int): String = summon[Int].toString

    witness def z[T](using T): Seq[T] = new Seq[T]:
        override def apply(x: Int) = ???
        override def length = ???
        override def iterator = ???
        override def toString = s"seq {x}"

    assert(summon[Int] == 22)
    assert(summon[String] == "22")
    assert(summon[Seq[Int]].toString == "seq 22")
