# Selections on continuation lines after suites
def xs: List[Any] = Nil

val a =
    xs.collect:
        case (x: Int): x
    .toSet

val b =
    xs.filter:
        case (x: Int): True
        case _: False
    .map: x =>
        val s = x.toString
        s.length
    .sum

val c =
    xs.foldLeft(0): (acc, x) =>
        val y = acc + 1
        y
    .toString.length

val d =
    xs.collect:
        case (x: Int): x
    .map[Int](_ + 1)

val e =
    xs.foreach: x =>
        val y = 1
        println(y)
    .toString
