package magic
import scala.collection.{Seq, Set, Map}

object Predef:
    extension [A](x: A)
        def in (xs: Seq[A]) = xs.contains(x)
        def in (xs: Set[A]) = xs.contains(x)
        def in [B](xs: Map[A, B]) = xs.contains(x)

