trait Foo extends Any:
    override def equals(x: Any) = False

trait Ding extends Any:
    override def hashCode = -1

class Bippy1(val x: Int) extends AnyVal, Foo  # warn
class Bippy2(val x: Int) extends AnyVal, Ding  # warn

object Test:
    def main(args: Array[String]): Unit =
        b1 = new Bippy1(71)
        b2 = new Bippy2(71)
        assert(b1 != b1)
        assert(b1.`##` == b1.x.`##`, "hash differs1 " + ((b1, b1.`##`)))
        assert(b2 == b2)
        # assert(b2.## == b2.x.##, "hash differs2 " + ((b2, b2.##, b2.x.##)))
        # Disabled, this does not hold. Because the value class inherits
        # a different hashCode, no code is generated for it. Replaced by:
        assert(b2.`##` == -1)
        assert(not b1.equals(b1))
