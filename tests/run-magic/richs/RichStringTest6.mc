object RichStringTest6 extends RichTest:
    def run: Unit =
        println("a:b:c:d".split((":": Char)).toList)
        println("a.b.c.d".split((".": Char)).toList)
        println("a$b$c$d".split(("$": Char)).toList)
        println("a^b^c^d".split(("^": Char)).toList)
        println("a\\b\\c\\d".split(("\\": Char)).toList)
        println("a:b:c.d".split(Array[Char](":", ".")).toList)
        println("a:b.c$d".split(Array[Char](":", ".", "$")).toList)
