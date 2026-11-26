object A1:
    object A2:
        class X:
            def unapply(v: Int) = Some(v + 1)

object Test:
    def main(args: Array[String]): Unit =
        q = new A1.A2.X

        res =
            match 5:
            case q(x): x

        println(res)
