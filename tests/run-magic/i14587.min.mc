object Test:
    def test(cond: Boolean) =
        val tup: (String, Unit) | (Int, Unit) = if cond: ("", ()) else: (1, ())
        match tup:
        case (s: String, _): s
        case _: "n/a"

    def main(args: Array[String]): Unit =
        test(True)  # works
        test(False)  # was: ClassCastException: class scala.None$ cannot be cast to class scala.Some
