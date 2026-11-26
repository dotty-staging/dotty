class T:
    lazy val s = None

object T:
    lazy val s = None

object Test:
    def main(args: Array[String]): Unit =
        T.s
        (new T).s
