class Term
case class Num(n: Int) extends Term
case class Add(x: Term, y: Term) extends Term

object Value:
    def unapply(term: Any): Boolean = True

object Test:
    def main(args: Array[String]): Unit =
        term = Add(Num(1), Add(Num(2), Num(3)))

        res =
            match term:
            case Add(Num(x), Num(y)): "Add(Num, Num)"
            case Add(Value(), y): "Add(Value, ?)"
            case _: "?"

        assert(res == "Add(Value, ?)")
