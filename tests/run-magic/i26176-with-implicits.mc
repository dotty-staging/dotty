trait Sp[T]

class C[T](val xs: List[T])(using ev: Sp[T]):
    inline def m: C[T] =
        new C[T](xs):
            pass

object Test:
    witness val given_Sp_Int: Sp[Int] =
        new Sp[Int]:
            pass

    def main(args: Array[String]): Unit =
        c = new C[Int](List(1, 2, 3))
        c.m
