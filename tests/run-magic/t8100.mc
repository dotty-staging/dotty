object Test:
    from scala.util import Try

    def main(args: Array[String]): Unit =
        def stream = LazyList.`from`(0).take(100000).map(n => `None`)
        println(Try(stream.flatten.length))
