object Trace:
    private var results := List[Any]()

    def apply[A](a: A) =
        results ::= a
        a

    def fetchAndClear(): Seq[Any] =
        try: results.reverse
        finally: results := Nil

trait T(a: Any):
    val ta = a
    Trace(s"T.<init>({ta})")
    val t_val = Trace("T.val")

trait U(a: Any) extends T:
    val ua = a
    Trace(s"U.<init>({ua})")

object Test:
    def check(expected: Any) =
        actual = Trace.fetchAndClear()
        if (actual != expected): sys.error(s"\n{actual}\n{expected}")

    def main(args: Array[String]): Unit =
        local:
            class _anonymous_ extends T(Trace("ta")), U(Trace("ua"))
            _anonymous_()
        check(List("ta", "T.<init>(ta)", "T.val", "ua", "U.<init>(ua)"))
        local:
            class _anonymous_ extends U(Trace("ua")), T(Trace("ta"))
            _anonymous_()
        check(List("ta", "T.<init>(ta)", "T.val", "ua", "U.<init>(ua)"))
