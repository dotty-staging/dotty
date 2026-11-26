import scala.collection.{Seq, Set, Map}
package object magic:

    extension [A](x: A)
        infix def in (xs: Seq[A]) = xs.contains(x)
        infix def in (xs: Set[A]) = xs.contains(x)
        infix def in [B](xs: Map[A, B]) = xs.contains(x)

    transparent inline def local[T](inline x: T): T = x

    /** A statement that does nothing, for instance the body of an anonymous class */
    inline def pass: Unit = ()

    extension (sc: StringContext)
        inline def r(args: Any*): String = sc.raw(args*)
