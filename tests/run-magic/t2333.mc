class A:
    def whatever(): Unit =
        lazy val a = 1

        lazy val b =
            try: 2
            except Throwable: 0

        a
        b

object Test:
    def main(a: Array[String]): Unit =
        a = new A
        a.whatever()
