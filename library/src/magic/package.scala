import scala.collection.{Seq, Set, Map}
import scala.collection.{BuildFrom, IterableOps, LazyZip2}
import scala.collection.mutable.{Growable, ListBuffer}

package object magic:

    extension [A](x: A)
        infix def in (xs: Seq[A]) = xs.contains(x)
        infix def in (xs: Set[A]) = xs.contains(x)
        infix def in [B](xs: Map[A, B]) = xs.contains(x)

        def matchWith[B](f: PartialFunction[A, B]): B = f(x)

    transparent inline def local[T](inline x: T): T = x

    /** The language features. `magic.language` is the same object as `scala.language`,
     *  so features can be imported from either, e.g. `from magic.language import adhocExtensions`.
     */
    final val language: scala.language.type = scala.language

    /** A statement that does nothing, for instance the body of an anonymous class */
    inline def pass: Unit = ()

    def ord(s: String): Int =
        require(s.length == 1)
        s(0)

    /** The string consisting of the character with Unicode code point `x`.
     *  A code point above 0xFFFF gives a string of two UTF-16 chars.
     */
    def chr(x: Int): String =
        require(Character.isValidCodePoint(x), s"chr() arg not in range(0x110000): $x")
        String(Character.toChars(x))

    extension (sc: StringContext)
        inline def r(args: Any*): String = sc.raw(args*)
        /** The character `x` in a character literal `c'x'` or `c"x"`. The compiler
         *  replaces character literals by Char constants, so this method is called
         *  only if `c` is used in other ways.
         */
        def c(args: Any*): Char =
            if args.isEmpty && sc.parts.length == 1 && sc.parts(0).length == 1 then sc.parts(0)(0)
            else throw IllegalArgumentException("malformed character literal")

    /** The scope of a `traverse` call, to which `yield` adds elements */
    final class TraverseScope[-B] private[magic] (private[magic] val buf: Growable[B])

    extension [A, CC[_]](xs: IterableOps[A, CC, ?])
        /** The collection of all elements that `f` yields for the elements of `xs`, in
         *  the order they are yielded. `f` can yield any number of elements, so
         *
         *      xs.traverse: x =>
         *          if p(x):
         *              yield: g(x)
         *
         *  is the same as `for x <- xs if p(x) yield g(x)`.
         */
        def traverse[B](f: A => TraverseScope[B] ?=> Unit): CC[B] =
            val b = xs.iterableFactory.newBuilder[B]
            val scope = TraverseScope(b)
            xs.foreach(x => f(x)(using scope))
            b.result()

    extension [A](xs: Option[A])
        /** Like `traverse` on collections. If more than one element is yielded,
         *  the result is the first one.
         */
        def traverse[B](f: A => TraverseScope[B] ?=> Unit): Option[B] =
            val buf = ListBuffer[B]()
            val scope = TraverseScope(buf)
            xs.foreach(x => f(x)(using scope))
            buf.headOption

    extension [A1, A2, C1](xs: LazyZip2[A1, A2, C1])
        /** Like `traverse` on collections, for pairs of elements of zipped collections.
         *  As with `map` on `xs`, the result is built like the first collection, so
         *  `xs.lazyZip(ys).traverse: (x, y) => ...` is a list if `xs` is a list.
         */
        def traverse[B, C](f: ((A1, A2)) => TraverseScope[B] ?=> Unit)(using bf: BuildFrom[C1, B, C]): C =
            xs.flatMap: (x1, x2) =>
                val buf = ListBuffer[B]()
                f((x1, x2))(using TraverseScope(buf))
                buf

    /** Add `elem` to the result of the enclosing `traverse` */
    def `yield`[B](elem: B)(using scope: TraverseScope[B]): Unit = scope.buf += elem

