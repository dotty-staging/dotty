case class A() extends Exception

@main def Test: Unit =
    try: raise A()
    except Throwable as _ex_ :
        match _ex_ :
        case A(): ()  # OK
        case (ex: Exception): raise RuntimeException("should not reach here: " + ex)
        case _: raise
