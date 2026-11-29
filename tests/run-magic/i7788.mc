trait Show[-A]:
    def show(a: A): String

witness val given_Show_String: Show[String] = x => x
witness val given_Show_Int: Show[Int] = _.toString

witness def showEither[A, B](using sA: Show[A])(using Show[B]): Show[Either[A, B]] =
    _.fold(a => s"Left({summon[Show[A]].show(a)})", b => s"Right({summon[Show[B]].show(b)})")

witness def given_Show_A_B[A, B](using sA: Show[A])(using sB: Show[B]): Show[(A, B)] =
    (a, b) => s"({sA.show(a)}), {sB.show(b)})"

@main def Test =
    println(summon[Show[(Int, String)]].show((0, "hello")))
    println(summon[Show[Either[Int, String]]].show(Left(-1)))
    println(summon[Show[Either[Int, String]]].show(Right("success message")))
