object Test:
    def main(args: Array[String]): Unit =
        a = 5.asInstanceOf[Unit]

        b =
            local:
                println("hello!")
                5
            .asInstanceOf[Unit]
