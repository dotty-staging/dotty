inline def flatConcat2[A, B](a: A, b: B) =
    match b:
    case (bs: *:[bh, bt]): a *: bs

@main def Test =
    val x: (Int, Int, Int) = flatConcat2(1, (2, 3))
