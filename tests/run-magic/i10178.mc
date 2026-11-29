@main def Test: Unit =
    for x in Option(23):
        witness val given_Int: Int = x
        assert(summon[Int] == 23)
    for y in Option("ok"):
        witness val q: String = y
        assert(summon[String] == "ok")
    for z in Option(("key", True)):
        witness val q: String = z._1
        witness val u: Boolean = z._2
        assert(summon[String] == "key")
        assert(summon[Boolean] == True)
    for w in Option(("no", False)):
        witness val given_String: String = w._1
        witness val given_Boolean: Boolean = w._2
        assert(summon[String] == "no")
        assert(summon[Boolean] == False)
    for (witness _: Int) in Option(23): assert(summon[Int] == 23)
    for (witness q: String) in Option("ok"): assert(summon[String] == "ok")
    for (witness q: String, witness u: Boolean) in Option(("key", True)):
        assert(summon[String] == "key")
        assert(summon[Boolean] == True)
    for (witness _: String, witness _: Boolean) in Option(("no", False)):
        assert(summon[String] == "no")
        assert(summon[Boolean] == False)
