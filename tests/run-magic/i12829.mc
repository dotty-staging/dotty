object Test:
    class Foo:
        var buf := ""
        def add(v: String): Unit = buf += v

        inline def +=(inline v: String): {self} =
            add(v)
            self

    def main(sa: Array[String]): Unit =
        var fooVar := new Foo
        fooVar += "a" += "b" += "c"
        println(fooVar.buf)  # Prints: abc
        fooVal = new Foo
        fooVal += "a" += "b" += "c"
        println(fooVal.buf)  # Printed: c     // Expected abc
