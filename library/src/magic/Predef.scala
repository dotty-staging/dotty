package magic
import scala.collection.{Seq, Set, Map}

object Predef:
    extension [A](x: A)
        infix def in (xs: Seq[A]) = xs.contains(x)
        infix def in (xs: Set[A]) = xs.contains(x)
        infix def in [B](xs: Map[A, B]) = xs.contains(x)

    transparent inline def local[T](inline x: T): T = x