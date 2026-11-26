class Testable(val c: String) extends AnyVal:
    def matching(cases: *Boolean) = cases `contains` True

object Test extends App:
    assert(new Testable("").matching(True, False))
