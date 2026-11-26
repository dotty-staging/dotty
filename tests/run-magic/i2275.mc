# scalajs: --skip

object Test:
    var count := 0

    lazy val x: Int =
        if (count < 100):
            count += 1
            ???
        1

    def main(args: Array[String]): Unit =
        def fetchLazy(): Unit =
            try: x
            except Throwable: fetchLazy()

        for _ in 0 `until` 10: new Thread(() => fetchLazy()).start()
