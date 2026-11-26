class NullArgumentException(msg: String) extends IllegalArgumentException(msg)
trait Suite

class Suites(suitesToNest: *Suite):
    if suitesToNest == None: raise NullArgumentException("The passed suites splice is null")
    for s in suitesToNest:  # triggers NullPointerException
        if s == None: raise new NullArgumentException("One of the passed suite was null")

@main def Test =
    val aNull: Array[Suite] = None
    try:
        new Suites(*aNull)
        raise IllegalStateException("Should not be reached")
    except NullArgumentException as ex: println(s"ok, expected: {ex}")
