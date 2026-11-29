object RichCharTest1 extends RichTest:
    def run: Unit =
        println("\n" + getObjectName + ":")
        println(("1": Char).asDigit == 1)
        println(("A": Char).asDigit == 10)

# object RichCharTest2 extends RichTest {
#   case class C(s: String) {
#     private val it = s.iterator
#     private var c: Char = _
#     def ch(): Char = c
#     def nextch(): Unit = { c = if (it.hasNext) it.next else ';' }
#     def err(msg: String) = println(msg)
#     nextch()
#   }
#   def run {
#     println("\n" + getObjectName + ":")
#     val c1 = C("x4A;")
#     val s1 = xml.Utility.parseCharRef(c1.ch, c1.nextch, c1.err)
#     val c2 = C("74;")
#     val s2 = xml.Utility.parseCharRef(c2.ch, c2.nextch, c2.err)
#     println(s1 == s2)
#   }
# }
