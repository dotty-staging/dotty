# Test that we correctly handle scrutinees with type `Null` or `Nothing`.
object Test:
    def main(args: Array[String]): Unit =
        class B[T]

        object B:
            def unapply[T](x: Any): Option[B[T]] = `None`

        try:
            val B(_) = None
        except MatchError as e: println("match error")
        match None:
        case None:
            try:
                match None:
                case Some(_): ()
            except MatchError as e: println("match error nested")
        try:
            match ??? :
            case (_, _): ()
            case _: ()
        except NotImplementedError as e: println("not implemented error")
