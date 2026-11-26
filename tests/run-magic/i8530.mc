object MyBoooleanUnapply:
    inline def unapply(x: Int): Boolean = True

object MyOptionUnapply:
    inline def unapply(x: Int): Option[Long] = Some(x)

object MyPolyUnapply:
    inline def unapply[T](x: T): Option[T] = Some(x)

object MySeqUnapply:
    inline def unapplySeq(x: Int): Seq[Int] = Seq(x, x + 1)

object MyWhiteboxUnapply:
    transparent inline def unapply(x: Int): Option[Any] = Some(x)

object MyWhiteboxUnapply1:
    transparent inline def unapply(using DummyImplicit)(x: Int)(using DummyImplicit): Option[Any] =
        Some(x)

object MyWhiteboxUnapply2:
    transparent inline def unapply(using DummyImplicit)(using DummyImplicit)(x: Int)(using DummyImplicit)(using DummyImplicit): Option[Any] =
        Some(x)

@main def Test =
    match 1:
    case MyBoooleanUnapply(): println("MyBoooleanUnapply")
    match 2:
    case MyOptionUnapply(y): println(y)
    match 3:
    case MyPolyUnapply(a): println(a)
    match 4:
    case MySeqUnapply(a, b): println((a, b))
    match 5:
    case MyWhiteboxUnapply(x): println(x: Int)
    match 6:
    case MyWhiteboxUnapply1(x): println(x: Int)
    match 7:
    case MyWhiteboxUnapply2(x): println(x: Int)
end Test
