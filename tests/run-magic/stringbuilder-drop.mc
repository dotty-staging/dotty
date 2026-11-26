object Test:
    def main(args: Array[String]): Unit =
        s = (new StringBuilder ++= "hello world") `dropRight` 1
        assert("" + s == "hello worl")
