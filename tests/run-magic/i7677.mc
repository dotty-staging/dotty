object Test:
    def main(args: Array[String]): Unit =
        val a: Double = Double.NaN
        eval = (a <= 0) or ((10: Long) <= 0)
        assert(not eval)
        eval2 = (Double.NaN <= 0) or ((10: Long) <= 0)
        assert(not eval2)
        val b: Float = Float.NaN
        eval3 = (b <= 0) or ((10: Long) <= 0)
        assert(not eval3)
        eval4 = (Float.NaN <= 0) or ((10: Long) <= 0)
        assert(not eval4)
