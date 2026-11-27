object Test:
    def main(args: Array[String]): Unit =
        i2s = (x: Int) => ""
        assert(i2s.asInstanceOf.asInstanceOf[AnyRef => String].apply(None) == "")
        i2i = (x: Int) => x + 1
        assert(i2i.asInstanceOf[AnyRef => Int].apply(None) == 1)

class Test:
    asInstanceOf[Nothing].asInstanceOf[AnyRef => String]
    asInstanceOf[Nothing].asInstanceOf[AnyRef => String].apply(None)
