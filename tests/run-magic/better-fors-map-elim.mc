enum MyOption[+A]:
    case MySome(x: A)
    case MyNone

    def map[B](f: A => B): MyOption[B] =
        match self:
        case MySome(x): ???  #MySome(f(x))
        case MyNone: ???  #MyNone

    def flatMap[B](f: A => MyOption[B]): MyOption[B] =
        match self:
        case MySome(x): f(x)
        case MyNone: MyNone

object MyOption:
    def apply[A](x: A): MyOption[A] = MySome(x)

@main def Test =
    val _ = [() for a in MyOption(1) for b in MyOption(())]
    val _ = [b for a in MyOption(1) for b in MyOption(2)]
    val _ = [(b, c) for a in MyOption(1) for (b, c) in MyOption((2, 3))]
    val _ = [(b, (c, d)) for a in MyOption(1) for (b, (c, d)) in MyOption((2, (3, 4)))]
    extension (i: Int) def map[A](f: Int => A): A = ???
    val _ = [j for j in 42]
    val _ = [x for x = 42 for x in MyOption(x)]
