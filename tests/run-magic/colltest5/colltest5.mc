object colltest5:
    object strawman:
        object collections:
            from .Predef import augmentString as _, wrapString as _, *
            from scala.reflect import ClassTag
            from .annotation.unchecked import uncheckedVariance, uncheckedCaptures
            from .annotation import tailrec
            from .caps import any
            from .caps.unsafe import unsafeAssumeSeparate, untrackedCaptures

            object CollectionStrawMan5:
                """ A strawman architecture for new collections. It contains some
                    example collection classes and methods with the intent to expose
                    some key issues. It would be good to compare this to other
                    implementations of the same functionality, to get an idea of the
                    strengths and weaknesses of different collection architectures.

                    For a test file, see tests/run/CollectionTests.scala.
                """
                #[ ------------ Base Traits -------------------------------- ]#

                type AnyIterableOnce[A] = IterableOnce[A]^

                trait IterableOnce[+A]:
                    """ Iterator can be used only once"""
                    val self: AnyIterableOnce[A]
                    def iterator: Iterator[A]^{self}

                trait FromIterable:
                    """ Base trait for instances that can construct a collection from an iterable"""
                    type C[X] <: Iterable[X]^
                    def fromIterable[B](it: Iterable[B]^{self, any}): C[B]^{it}

                trait IterableFactory extends FromIterable:
                    """ Base trait for companion objects of collections"""
                    def empty[A]: C[A] = fromIterable(View.Empty)
                    def apply[A](xs: *A): C[A] = fromIterable(View.Elems(*xs))

                trait Iterable[+A] extends IterableOnce[A], IterableLike[A]:
                    """ Base trait for generic collections"""
                    val self: Iterable[A]^
                    type C[X] <: Iterable[X]^
                    #[protected]# def coll: Iterable[A]^{self} = self
                    def knownLength: Int = -1

                trait Seq[+A] extends Iterable[A], SeqLike[A]:
                    """ Base trait for sequence collections"""
                    val self: Seq[A]
                    type C[X] <: Seq[X]
                    def apply(i: Int): A
                    def length: Int

                trait SeqFactory extends IterableFactory:
                    type C[X] <: Seq[X]
                    def fromIterable[B](it: Iterable[B]^{self, any}): C[B]

                trait Buildable[+A] extends Iterable[A]:
                    """ Base trait for strict collections"""
                    #[protected]# def newBuilder: Builder[A, Repr] @uncheckedVariance

                    override def partition(p: A => Boolean): (Repr, Repr) =
                        l = newBuilder
                        r = newBuilder
                        iterator.foreach(x => (if (p(x)): l else: r) += x)
                        (l.result, r.result)
                    # one might also override other transforms here to avoid generating
                    # iterators if it helps efficiency.

                trait Builder[-A, +To]:
                    """ Base trait for collection builders"""
                    def +=(x: A): {self}
                    def result: To

                    def ++=(xs: IterableOnce[A]^): {self} =
                        xs.iterator.foreach(+=)
                        self

                #[ ------------ Operations ----------------------------------- ]#

                trait IterableLike[+A] extends FromIterable, IterableOps[A], IterablePolyTransforms[A], IterableMonoTransforms[A]:  # sound bcs of VarianceNote
                    """ Base trait for Iterable operations

                        VarianceNote
                        ============

                        We require that for all child classes of Iterable the variance of
                        the child class and the variance of the `C` parameter passed to `IterableLike`
                        are the same. We cannot express this since we lack variance polymorphism. That's
                        why we have to resort at some places to write `C[A @uncheckedVariance]`.
                    """
                    type Repr = C[A] @uncheckedVariance

                    #[protected]# def fromLikeIterable(coll: Iterable[A] @uncheckedVariance^{self, any}): Repr @uncheckedVariance^{coll} =
                        fromIterable(coll)

                trait SeqLike[+A] extends IterableLike[A], SeqMonoTransforms[A], SeqPolyTransforms[A]:  # sound bcs of VarianceNote
                    """ Base trait for Seq operations"""
                    val self: SeqLike[A]
                    type C[X] <: Seq[X]
                    def fromIterable[B](coll: Iterable[B]^): C[B]

                    override #[protected]# def fromLikeIterable(coll: Iterable[A] @uncheckedVariance^): Repr =
                        fromIterable(coll)

                trait IterableOps[+A] extends Any:
                    val self: IterableOps[A]^
                    def iterator: Iterator[A]^{self}
                    def foreach(f: A => Unit): Unit = iterator.foreach(f)
                    def foldLeft[B](z: B)(op: (B, A) => B): B = iterator.foldLeft(z)(op)
                    def foldRight[B](z: B)(op: (A, B) => B): B = iterator.foldRight(z)(op)
                    def indexWhere(p: A => Boolean): Int = iterator.indexWhere(p)
                    def isEmpty: Boolean = not iterator.hasNext
                    def head: A = iterator.next()
                    def view: View[A]^{self} = View.fromIterator(iterator)

                trait IterableMonoTransforms[+A] extends Any:
                    val self: IterableMonoTransforms[A]^
                    type Repr
                    #[protected]# def coll: Iterable[A]^{self}
                    #[protected]# def fromLikeIterable(coll: Iterable[A] @uncheckedVariance^{self, any}): Repr^{coll}
                    def filter(p: A => Boolean): Repr^{self, p} = fromLikeIterable(View.Filter(coll, p))

                    def partition(p: A => Boolean): (Repr^{self, p}, Repr^{self, p}) =
                        pn = View.Partition(coll, p)
                        (fromLikeIterable(pn.left), fromLikeIterable(pn.right))

                    def drop(n: Int): Repr^{self} = fromLikeIterable(View.Drop(coll, n))
                    def to(fi: FromIterable): fi.C[A @uncheckedVariance]^{self} = fi.fromIterable(coll)

                trait IterablePolyTransforms[+A] extends Any:
                    val self: IterablePolyTransforms[A]^
                    type C[A]
                    #[protected]# def coll: Iterable[A]^{self}
                    def fromIterable[B](coll: Iterable[B]^{self, any}): C[B]^{coll}
                    def map[B](f: A => B): C[B]^{self, f} = fromIterable(View.Map(coll, f))
                    def flatMap[B](f: A => IterableOnce[B]^): C[B]^{self, f} = fromIterable(View.FlatMap(coll, f))
                    def ++[B >: A](xs: IterableOnce[B]^): C[B]^{self, xs} = fromIterable(View.Concat(coll, xs))

                    def zip[B](xs: IterableOnce[B]^): C[(A @uncheckedVariance, B)]^{self, xs} =
                        fromIterable(View.Zip(coll, xs))
                    # sound bcs of VarianceNote

                trait SeqMonoTransforms[+A] extends Any, IterableMonoTransforms[A]:
                    val self: SeqMonoTransforms[A]

                    def reverse: Repr =
                        var xs: List[A] := Nil
                        var it := coll.iterator
                        while (it.hasNext): xs := new Cons(it.next(), xs)
                        fromLikeIterable(xs)

                    override #[protected]# def fromLikeIterable(coll: Iterable[A] @uncheckedVariance^): Repr
                    override def filter(p: A => Boolean): Repr = fromLikeIterable(View.Filter(coll, p))

                    override def partition(p: A => Boolean): (Repr, Repr) =
                        pn = View.Partition(coll, p)
                        (fromLikeIterable(pn.left), fromLikeIterable(pn.right))

                    override def drop(n: Int): Repr = fromLikeIterable(View.Drop(coll, n))

                    override def to(fi: FromIterable): fi.C[A @uncheckedVariance] =
                        # variance seems sound because `to` could just as well have been added
                        # as a decorator. We should investigate this further to be sure.
                        fi.fromIterable(coll)

                trait SeqPolyTransforms[+A] extends Any, IterablePolyTransforms[A]:
                    val self: SeqPolyTransforms[A]
                    type C[A]
                    override def fromIterable[B](coll: Iterable[B]^): C[B]
                    override def map[B](f: A => B): C[B] = fromIterable(View.Map(coll, f))
                    override def flatMap[B](f: A => IterableOnce[B]^): C[B] = fromIterable(View.FlatMap(coll, f))
                    override def ++[B >: A](xs: IterableOnce[B]^): C[B] = fromIterable(View.Concat(coll, xs))

                    override def zip[B](xs: IterableOnce[B]^): C[(A @uncheckedVariance, B)] =
                        fromIterable(View.Zip(coll, xs))

                #[ --------- Concrete collection types ------------------------------- ]#

                sealed trait List[+A] extends Seq[A], SeqLike[A], Buildable[A]:
                    """ Concrete collection type: List"""
                    private val _self_ : {self} = self
                    type C[X] = List[X]
                    def isEmpty: Boolean
                    def head: A
                    def tail: List[A]

                    def iterator =
                        new Iterator[A]:
                            @untrackedCaptures private var current := _self_
                            def hasNext = not current.isEmpty

                            def next() =
                                r = current.head
                                current := current.tail
                                r

                    def fromIterable[B](c: Iterable[B]^): List[B] = List.fromIterable(c)

                    def apply(i: Int): A =
                        require(not isEmpty)
                        if (i == 0): head else: tail.apply(i - 1)

                    def length: Int = if (isEmpty): 0 else: 1 + tail.length
                    #[protected]# def newBuilder = new ListBuffer[A @uncheckedVariance @uncheckedCaptures]

                    def ++:[B >: A](prefix: List[B]): List[B] =
                        if (prefix.isEmpty): self else: Cons(prefix.head, prefix.tail ++: self)

                    override def ++[B >: A](xs: IterableOnce[B]^): List[B] =
                        match xs:
                        case (xs: List[B]): self ++: xs
                        case _: fromIterable(View.Concat(self, xs))

                    override def drop(n: Int) = if (n > 0): tail.drop(n - 1) else: self

                case class Cons[+A](x: A, @untrackedCaptures private[collections] var next: List[A @uncheckedVariance @uncheckedCaptures]) extends List[A]:  # sound because `next` is used only locally
                    override def isEmpty = False
                    override def head = x
                    def tail = next

                case object Nil extends List[Nothing]:
                    override def isEmpty = True
                    override def head = ???
                    def tail = ???

                object List extends SeqFactory:
                    type C[X] = List[X]

                    def fromIterable[B](coll: Iterable[B]^): List[B] =
                        match coll:
                        case (coll: List[B]): coll
                        case _: ListBuffer.fromIterable[B @uncheckedCaptures](coll).result

                class ListBuffer[A] extends Seq[A], SeqLike[A], Builder[A, List[A]]:
                    """ Concrete collection type: ListBuffer"""
                    type C[X] = ListBuffer[X]
                    @untrackedCaptures private var first: List[A] := Nil
                    @untrackedCaptures private var last: List[A] := Nil
                    @untrackedCaptures private var aliased := False
                    def iterator = first.iterator
                    def fromIterable[B](coll: Iterable[B]^): ListBuffer[B] = ListBuffer.fromIterable(coll)
                    def apply(i: Int) = first.apply(i)
                    def length = first.length

                    private def copyElems(): Unit =
                        buf = ListBuffer.fromIterable(result)
                        first := buf.first
                        last := buf.last
                        aliased := False

                    def result =
                        aliased := True
                        first

                    def +=(elem: A) =
                        if (aliased): copyElems()
                        last1 = Cons(elem, Nil)
                        match last:
                        case (last: Cons[A]): last.next := last1
                        case _: first := last1
                        last := last1
                        self

                    override def toString: String =
                        if (first.isEmpty): "ListBuffer()"
                        else:
                            b = new StringBuilder("ListBuffer(").append(first.head)
                            first.tail.foldLeft(b)(_.append(", ").append(_)).append(")").toString

                object ListBuffer extends SeqFactory:
                    type C[X] = ListBuffer[X]
                    def fromIterable[B](coll: Iterable[B]^): ListBuffer[B] = new ListBuffer[B] ++= coll

                class ArrayBuffer[A](@untrackedCaptures initElems: Array[AnyRef]^, initLength: Int) extends Seq[A], SeqLike[A], Builder[A, ArrayBuffer[A]]:
                    """ Concrete collection type: ArrayBuffer"""
                    #this: ArrayBuffer[A] =>
                    type C[X] = ArrayBuffer[X]
                    @untrackedCaptures private var elems: Array[AnyRef]^ := initElems
                    @untrackedCaptures private var start := 0
                    @untrackedCaptures private var end := initLength
                    def apply(n: Int) = elems(start + n).asInstanceOf[A]
                    def length = end - start
                    override def knownLength = length
                    override def view = new ArrayBufferView(elems, start, end)
                    def iterator = view.iterator
                    def fromIterable[B](it: Iterable[B]^): ArrayBuffer[B] = ArrayBuffer.fromIterable(it)

                    def +=(elem: A): {self} =
                        if (end == elems.length):
                            if (start > 0):
                                Array.copy(elems, start, elems, 0, length)
                                end -= start
                                start := 0
                            else:
                                newelems = new Array[AnyRef](end * 2)
                                Array.copy(elems, 0, newelems, 0, end)
                                elems := newelems
                        elems(end) := elem.asInstanceOf[AnyRef]
                        end += 1
                        self

                    def result = self
                    def trimStart(n: Int): Unit = start += n `max` 0

                    override def ++[B >: A](xs: IterableOnce[B]^): ArrayBuffer[B] =
                        match xs:
                        case (xs: ArrayBuffer[B] @unchecked):
                            elems = new Array[AnyRef](length + xs.length)
                            Array.copy(self.elems, self.start, elems, 0, self.length)
                            Array.copy(xs.elems, xs.start, elems, self.length, xs.length)
                            ArrayBuffer(elems, elems.length)
                        case _: fromIterable(View.Concat(self, xs))

                    override def toString = s"ArrayBuffer({elems.slice(start, end).mkString(", ")})"

                object ArrayBuffer extends SeqFactory:
                    type C[X] = ArrayBuffer[X]

                    def fromIterable[B](coll: Iterable[B]^): ArrayBuffer[B] =
                        if (coll.knownLength >= 0):
                            elems = new Array[AnyRef](coll.knownLength)
                            it = coll.iterator
                            for i in 0 `until` elems.length: elems(i) := it.next().asInstanceOf[AnyRef]
                            (ArrayBuffer[B](elems, elems.length): ArrayBuffer[B])
                        else:
                            buf = ArrayBuffer[B]()
                            it = coll.iterator
                            while (it.hasNext): buf += it.next()
                            (buf: ArrayBuffer[B])

                    private def apply[A](@untrackedCaptures initElems: Array[AnyRef]^, initLength: Int): ArrayBuffer[A] =
                        new ArrayBuffer[A](initElems, initLength)

                    def apply[A](): ArrayBuffer[A] = ArrayBuffer(new Array[AnyRef](16), 0)

                class ArrayBufferView[A](@untrackedCaptures val elems: Array[AnyRef]^, val start: Int, val end: Int) extends RandomAccessView[A]:
                    val self: ArrayBufferView[A]
                    def apply(n: Int) = elems(start + n).asInstanceOf[A]

                witness val given_Conversion_String_StringOps: Conversion[String, StringOps] = StringOps(_)
                """ Concrete collection type: String"""

                into class StringOps(val s: String) extends IterableOps[Char], SeqMonoTransforms[Char], IterablePolyTransforms[Char]:
                    val self: StringOps
                    type Repr = String
                    type C[X] = List[X]
                    #[protected]# def coll = new StringView(s)
                    def iterator = coll.iterator

                    #[protected]# def fromLikeIterable(coll: Iterable[Char]^): String =
                        sb = new StringBuilder
                        for ch in coll: sb.append(ch)
                        sb.toString

                    def fromIterable[B](coll: Iterable[B]^): List[B] = List.fromIterable(coll)

                    def map(f: Char => Char): String =
                        sb = new StringBuilder
                        for ch in s: sb.append(f(ch))
                        sb.toString

                    def flatMap(f: Char => String): String =
                        sb = new StringBuilder
                        for ch in s: sb.append(f(ch))
                        sb.toString

                    def ++(xs: IterableOnce[Char]^): String =
                        sb = new StringBuilder(s)
                        for ch in xs.iterator: sb.append(ch)
                        sb.toString

                    def ++(xs: String): String = s + xs

                case class StringView(s: String) extends RandomAccessView[Char]:
                    val start = 0
                    val end = s.length
                    def apply(n: Int) = s.charAt(n)

                #[ ---------- Views -------------------------------------------------------]#

                trait View[+A] extends Iterable[A], IterableLike[A]:
                    """ Concrete collection type: View"""
                    val self: View[A]^
                    type C[X] = View[X]^{self}
                    override def view: {self} = self

                    override def fromIterable[B](c: Iterable[B]^{self, any}): View[B]^{self, c} =
                        match c:
                        case (c: View[B]): c
                        case _: View.fromIterator(c.iterator)

                trait RandomAccessView[+A] extends View[A]:
                    """ View defined in terms of indexing a range"""
                    def start: Int
                    def end: Int
                    def apply(i: Int): A

                    def iterator: Iterator[A]^{self} =
                        new Iterator[A]:
                            @untrackedCaptures private var current := start
                            def hasNext = current < end

                            def next(): A =
                                r = apply(current)
                                current += 1
                                r

                    override def knownLength = end - start `max` 0

                object View:
                    def fromIterator[A](it: ->{_root_.scala.caps.any} Iterator[A]^): View[A]^{it} =
                        new View[A]:
                            def iterator: Iterator[A]^{self} = it

                    case object Empty extends View[Nothing]:
                        def iterator: Iterator[Nothing] = Iterator.empty
                        override def knownLength = 0

                    case class Elems[A](xs: *A) extends View[A]:
                        def iterator: Iterator[A] = Iterator(*xs)
                        override def knownLength = xs.length

                    case class Filter[A](underlying: Iterable[A]^, p: A => Boolean) extends View[A]:
                        def iterator: Iterator[A]^{self} = underlying.iterator.filter(p)

                    object Filter:
                        def apply[A](underlying: Iterable[A]^, pp: A => Boolean, isFlipped: Boolean): Filter[A]^{underlying, pp} =
                            match underlying:
                            case (filter: Filter[A]):
                                unsafeAssumeSeparate:
                                    new Filter(filter.underlying, a => filter.p(a) and pp(a)).asInstanceOf[Filter[A]^{underlying, pp}]
                            # See filter-iterable.scala for a test where a variant of Filter
                            # works without the unsafeAssumeSeparate. But it requires significant
                            # changes compared to the version here.
                            case _: new Filter(underlying, pp)

                    case class Partition[A](underlying: Iterable[A]^, p: A => Boolean):
                        class Partitioned(expected: Boolean) extends View[A]:
                            uses self[Partition].underlying, self[Partition].p
                            val self: Partitioned^{self[Partition]}
                            def iterator: Iterator[A]^{self} = underlying.iterator.filter((x: A) => p(x) == expected)

                        val left: Partitioned^{self} = Partitioned(True)
                        val right: Partitioned^{self} = Partitioned(False)

                    case class Drop[A](underlying: Iterable[A]^, n: Int) extends View[A]:
                        def iterator: Iterator[A]^{self} = underlying.iterator.drop(n)

                        override def knownLength =
                            if (underlying.knownLength >= 0): underlying.knownLength - n `max` 0 else: -1

                    case class Map[A, B](underlying: Iterable[A]^, f: A => B) extends View[B]:
                        def iterator: Iterator[B]^{self} = underlying.iterator.map(f)
                        override def knownLength = underlying.knownLength

                    case class FlatMap[A, B](underlying: Iterable[A]^, f: A => IterableOnce[B]^) extends View[B]:
                        def iterator: Iterator[B]^{self} = underlying.iterator.flatMap(f)

                    case class Concat[A](underlying: Iterable[A]^, other: IterableOnce[A]^) extends View[A]:
                        def iterator: Iterator[A]^{self} = underlying.iterator ++ other

                        override def knownLength =
                            match other:
                            case (other: Iterable[_]) if underlying.knownLength >= 0 and other.knownLength >= 0:
                                underlying.knownLength + other.knownLength
                            case _: -1

                    case class Zip[A, B](underlying: Iterable[A]^, other: IterableOnce[B]^) extends View[(A, B)]:
                        def iterator: Iterator[(A, B)]^{self} = underlying.iterator.zip(other)

                        override def knownLength =
                            match other:
                            case (other: Iterable[_]) if underlying.knownLength >= 0 and other.knownLength >= 0:
                                underlying.knownLength `min` other.knownLength
                            case _: -1

                #[ ---------- Iterators ---------------------------------------------------]#

                trait Iterator[+A] extends IterableOnce[A]:
                    """ A core Iterator class"""
                    val self: Iterator[A]^
                    private val _self_ : {self} = self
                    def hasNext: Boolean
                    def next(): A
                    def iterator: {self} = self
                    def foldLeft[B](z: B)(op: (B, A) => B): B = if (hasNext): foldLeft(op(z, next()))(op) else: z
                    def foldRight[B](z: B)(op: (A, B) => B): B = if (hasNext): op(next(), foldRight(z)(op)) else: z
                    def foreach(f: A => Unit): Unit = while (hasNext): f(next())

                    def indexWhere(p: A => Boolean): Int =
                        var i := 0
                        while (hasNext):
                            if (p(next())): return i
                            i += 1
                        -1

                    def filter(p: A ->{any, self} Boolean): Iterator[A]^{self, p} =
                        new Iterator[A]:
                            @untrackedCaptures private var hd: A := compiletime.uninitialized
                            @untrackedCaptures private var hdDefined: Boolean := False

                            def hasNext: Boolean =
                                hdDefined or:
                                    while:
                                        if (not _self_.hasNext): return False
                                        hd := _self_.next()
                                        not p(hd)
                                    : ()
                                    hdDefined := True
                                    True

                            def next() =
                                if (hasNext):
                                    hdDefined := False
                                    hd
                                else: Iterator.empty.next()

                    def map[B](f: A => B): Iterator[B]^{self, f} =
                        new Iterator[B]:
                            def hasNext = _self_.hasNext
                            def next() = f(_self_.next())

                    def flatMap[B](f: A => IterableOnce[B]^): Iterator[B]^{self, f} =
                        new Iterator[B]:
                            @untrackedCaptures private var myCurrent: Iterator[B]^{self, f} := Iterator.empty

                            private def current =
                                while (not myCurrent.hasNext and _self_.hasNext): myCurrent := f(_self_.next()).iterator
                                myCurrent

                            def hasNext = current.hasNext
                            def next() = current.next()

                    def ++[B >: A](xs: IterableOnce[B]^): Iterator[B]^{self, xs} =
                        new Iterator[B]:
                            @untrackedCaptures private var myCurrent: Iterator[B]^{_self_, xs} := _self_
                            @untrackedCaptures private var first := True

                            private def current =
                                if (not myCurrent.hasNext and first):
                                    myCurrent := xs.iterator
                                    first := False
                                myCurrent

                            def hasNext = current.hasNext
                            def next() = current.next()

                    def drop(n: Int): Iterator[A]^{self} =
                        var i := 0
                        while (i < n and hasNext):
                            next()
                            i += 1
                        self

                    def zip[B](that: IterableOnce[B]^): Iterator[(A, B)]^{self, that} =
                        new Iterator[(A, B)]:
                            val thatIterator = that.iterator
                            def hasNext = _self_.hasNext and thatIterator.hasNext
                            def next() = (_self_.next(), thatIterator.next())

                object Iterator:
                    val empty: Iterator[Nothing] =
                        new Iterator[Nothing]:
                            def hasNext = False
                            def next() = raise new NoSuchElementException("next on empty iterator")

                    def apply[A](xs: *A): Iterator[A] =
                        new RandomAccessView[A]:
                            val start = 0
                            val end = xs.length
                            def apply(n: Int) = xs(n)
                        .iterator
