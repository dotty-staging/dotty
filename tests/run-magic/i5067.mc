# Test that we correctly handle scrutinees with type `Null` or `Nothing`.
object Test:
    def main(args: Array[String]): Unit =
        match None:
        case Some(_): println("matches Some")
        case (_, _): println("matches Pair")
        case None: println("matches null literal")
        type X = Null
        match (None: X):
        case Some(_): println("matches Some")
        case (_, _): println("matches Pair")
        case None: println("matches null literal")
        type Y = Nothing
        try:
            match (??? : Y):
            case Some(_): println("matches Some")
            case _: println("matches anything")
        except NotImplementedError as e: println("not implemented")
        try:
            val Some(_) = None
        except MatchError as e: println("match error")
        try:
            val Some(_) = ???
        except NotImplementedError as e: println("not implemented")
        val x: X = None
        try:
            val Some(_) = x
        except MatchError as e: println("match error")
