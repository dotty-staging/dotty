object Test extends App:
    try: scala.StringContext("p1", "p2", "p3").s("e1")
    except Throwable as ex: println(ex)
    try: scala.StringContext("p1").s("e1")
    except Throwable as ex: println(ex)
