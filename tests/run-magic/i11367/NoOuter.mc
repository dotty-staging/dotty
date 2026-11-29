trait NoOuter:
    val outerFields = getClass.getDeclaredFields.filter(_.getName.contains("$outer"))
    if outerFields.nonEmpty: println(s"{getClass} has outer fields")
