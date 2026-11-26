object Test:
    def main(args: Array[String]): Unit =
        bd5a = BigDecimal(5)
        mc = java.math.MathContext.DECIMAL32
        bd5b = BigDecimal(5, mc)
        assert(bd5b.mc == mc)
