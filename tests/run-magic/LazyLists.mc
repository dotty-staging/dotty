# package xcollections
from .annotation.unchecked import uncheckedVariance
from .compiletime import uninitialized

abstract class LazyList[+T]:
    private var myHead: T := uninitialized
    private var myTail: LazyList[T] := uninitialized
    private var myForced: LazyList[T] | Null := None
    #[protected]# def force(): LazyList[T]

    #[protected]# def set(hd: T @uncheckedVariance, tl: LazyList[T] @uncheckedVariance): LazyList[T] =
        assert(myForced == None, "implementation error: attempting to re-define existing LazyList")
        myHead := hd
        myTail := tl
        self

    def forced(): LazyList[T] =
        var myForced := self.myForced
        if myForced == None:
            myForced := force()
            self.myForced := myForced
            assert(myForced.myForced != None, "implementation error: LazyList was not forced")
            myForced
        else: myForced

    def isEmpty: Boolean = forced() `eq` LazyList.empty

    def head: T =
        e = forced()
        require(not e.isEmpty, "head on empty LazyList")
        e.myHead

    def tail: LazyList[T] =
        e = forced()
        require(not e.isEmpty, "tail on empty LazyList")
        e.myTail

    def fromIterable[T](xs: Iterable[T]) =
        match xs:
        case (xs: LazyList[T] @unchecked): xs
        case _: LazyList.fromIterator(xs.iterator)

object LazyList:
    val empty: LazyList[Nothing] =
        new:
            #[protected]# def force(): LazyList[Nothing] = self

    object `#::`:
        def unapply[T](xs: LazyList[T]): Option[(T, LazyList[T])] =
            if xs.isEmpty: `None` else: Some((xs.head, xs.tail))

    def fromIterator[T](it: Iterator[T]): LazyList[T] =
        new:
            #[protected]# def force() = if it.hasNext: set(it.next, fromIterator(it)) else: empty

    extension [T, U >: T](xs: LazyList[T]):
        def `#::`(x: U): LazyList[U] =
            new:
                #[protected]# def force(): LazyList[U] = set(x, xs)

        def ++(ys: LazyList[U]): LazyList[U] =
            new:
                #[protected]# def force() = if xs.isEmpty: ys.forced() else: set(xs.head, xs.tail ++ ys)

    extension [T, U](xs: LazyList[T]):
        def map(f: T => U): LazyList[U] =
            new:
                #[protected]# def force() = if xs.isEmpty: empty else: set(f(xs.head), xs.tail.map(f))

        def flatMap(f: T => LazyList[U]): LazyList[U] =
            new:
                #[protected]# def force(): LazyList[U] = if xs.isEmpty: empty else: f(xs.head) ++ xs.tail.flatMap(f)

        def foldLeft(z: U)(f: (U, T) => U): U = if xs.isEmpty: z else: xs.tail.foldLeft(f(z, xs.head))(f)

    extension [T](xs: LazyList[T]):
        def filter(p: T => Boolean): LazyList[T] =
            new:
                #[protected]# def force(): LazyList[T] =
                    if xs.isEmpty: empty
                    else if p(xs.head): set(xs.head, xs.tail.filter(p))
                    else: xs.tail.filter(p)

        def take(n: Int): LazyList[T] =
            if n <= 0: empty
            else:
                new:
                    #[protected]# def force(): LazyList[T] = if xs.isEmpty: xs else: set(xs.head, xs.tail.take(n - 1))

        def drop(n: Int): LazyList[T] =
            if n <= 0: xs
            else:
                new:
                    #[protected]# def force(): LazyList[T] =
                        def advance(xs: LazyList[T], n: Int): LazyList[T] =
                            if n <= 0 or xs.isEmpty: xs else: advance(xs.tail, n - 1)

                        advance(xs, n)
end LazyList
@main def Test() = ()
