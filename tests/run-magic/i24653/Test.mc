object Test:
    def main(args: Array[String]): UnitAlias.U =
        ms = classOf[Foo[Unit]].getDeclaredMethods().sortBy(_.getName())
        for m in ms: println(m)
