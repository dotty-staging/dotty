object Test:
    sealed trait Box[T]:
        def value: T

    case class IntBox(value: Int) extends Box[Int]
    witness def s1[T](using box: Box[T]): String = "generic: " + box.value
    witness def s2(using box: Box[Int]): String = "specific: " + box.value

    def test[T](using box: Box[T]): String =
        match box:
        case IntBox(_): implicitly[String]

    def main(args: Array[String]): Unit = println(test(using IntBox(1)))
