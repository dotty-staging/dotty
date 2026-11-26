object Test:
    def main(args: Array[String]): Unit =
        assert(123456789.round == 123456789)
        assert(math.round(123456789) == 123456789)
        assert((1234567890123456789: Long).round == (1234567890123456789: Long))
        assert(math.round((1234567890123456789: Long)) == (1234567890123456789: Long))
