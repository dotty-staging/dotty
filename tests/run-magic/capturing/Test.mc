object Test extends App:
    def printFields(obj: Any) =
        println(obj.getClass.getDeclaredFields.map(_.toString).sorted.toList.mkString("\n"))

    printFields(new MT(_ => ""))
