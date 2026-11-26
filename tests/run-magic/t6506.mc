object Test:
    def main(args: Array[String]): Unit =
        class _anonymous_ extends WL(new AnyRef `#::` S), T
        _anonymous_()

    object S:
        def `#::`(a: Any): Any = ()

    trait T
    class WL(a: Any)
