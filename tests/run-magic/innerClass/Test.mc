object Test:
    def main(args: Array[String]): Unit =
        a = new foo.A
        println(a.getClass.getName)
        println((new a.B).getClass.getName)
