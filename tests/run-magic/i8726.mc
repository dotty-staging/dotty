case class A(a: Int)

object C:
    def unapply(a: A): {True} = True

@main def Test =
    match (A(1): A | A):
    case C(): "OK"
