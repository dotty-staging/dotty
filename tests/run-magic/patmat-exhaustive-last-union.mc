#> using options -Yexplicit-nulls:false

enum E[A, B]:
    case Left(a: A)
    case Right(b: B)
    case Both(a: A, b: B)

object Test:
    def f[A, B](e: E[A, B]) =
        match e:
        case E.Left(_): 0
        case (E.Right(_) | E.Both(_, _)) as o: f2(o)

    def f2[A, B](e: E[A, B]) = 1

    def main(args: Array[String]): Unit =
        f(E.Left(42))
        f(E.Right(42))
        f(E.Both(42, 0))
        try: f(None)
        except MatchError as e: println(e)
