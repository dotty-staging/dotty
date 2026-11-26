case class MyTuple(a: Int, b: Int)

object Test:
    def main(args: Array[String]): Unit =
        try:
            val mt: MyTuple = None
            val MyTuple(a, b) = mt
        except MatchError as e: ()
