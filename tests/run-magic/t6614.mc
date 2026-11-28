object Test extends App:
    from scala.collection.mutable import Stack
    println:
        local:
            (0 `to` 10).traverse: i =>
                yield:
                    val `in` = Stack.tabulate(i)(_.toString)
                    (`in`, (`in` `filter` (_ => True)) == `in`)
        .mkString("\n")
