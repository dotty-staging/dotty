sealed trait ColumnOption
case object NoNull extends ColumnOption
case object PrimaryKey extends ColumnOption
case object lower extends ColumnOption

object Test:
    def main(args: Array[String]): Unit =
        l = List(PrimaryKey, NoNull, lower)
        # withFilter must be generated in these
        for case NoNull as option in l: println("Found " + option)
        for case `lower` as option in l: println("Found " + option)
        for case (`lower`, i) in l.zipWithIndex: println("Found " + i)
        # no withFilter
        for X in List("A single ident is always a pattern"): println(X)
        for `x` in List("A single ident is always a pattern"): println(`x`)
