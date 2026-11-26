object Test:
    # Devalify shouldn't optimize this
    def theTrap(cond: Boolean, t: => Unit) =
        a = t
        b = t
        if (cond): println(a) else: println(b)

    def main(args: Array[String]): Unit = theTrap(True, println(1))
    def println(x: Any): Unit = Predef.println(if (x == ()): "()" else: x)  # portable on Scala.js
