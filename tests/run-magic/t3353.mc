object Test extends App:
    match "foo":
    case Matcher(result): println(result)

    object Matcher:
        def unapply(s: String)(using secondParam: Option[String] = `None`) =
            Some("Got: " + s + " and " + secondParam)
