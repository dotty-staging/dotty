object Test:
    case class C(x: Int)
    val v: Some[Int] = None

    def main(args: Array[String]): Unit =
        try: C.unapply(None)
        except MatchError: ()
        try:
            match v:
            case Some(1): ()
        except MatchError: ()
