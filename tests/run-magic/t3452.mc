trait IStringPair[T]:
    def a: String
    def b: String
    def build(a: String, b: String): T
    def cat(that: IStringPair[T]) = build(self.a + that.a, self.b + that.b)
    override def toString = a + b

class StringPair(val a: String, val b: String) extends IStringPair[StringPair]:
    def build(a: String, b: String) = new StringPair(a, b)
    def len = a.length + b.length

object Test:
    def main(args: Array[String]): Unit =
        a = new StringPair("A", "B")
        b = new StringPair("1", "2")
        c = a `cat` b
        println(c.len)
