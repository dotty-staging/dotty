trait Generic[T]:
    type Repr
    def to(t: T): Repr
    def `from`(r: Repr): T

object Generic:
    type Aux[T, Repr0] = {_: Generic[T] with type Repr = Repr0}

object ListInstances:
    type LRepr[T] = Either[::[T], Either[{Nil}, Unit]]
    type CRepr[T] = (T, (List[T], Unit))
    type NRepr = Unit

    witness def genList[T]: Generic.Aux[List[T], LRepr[T]] =
        new Generic[List[T]]:
            type Repr = LRepr[T]

            def to(t: List[T]): Repr =
                match t:
                case hd :: tl: Left(::(hd, tl))
                case Nil as n: Right(Left(Nil))

            def `from`(r: Repr): List[T] =
                match (r: @unchecked):
                case Left(c): c
                case Right(Left(n)): n

    witness def genCons[T]: Generic.Aux[::[T], CRepr[T]] =
        new Generic[::[T]]:
            type Repr = CRepr[T]
            def to(t: ::[T]): Repr = (t.head, (t.tail, ()))
            def `from`(r: Repr): ::[T] = ::(r._1, r._2._1)

    witness def genNil: Generic.Aux[{Nil}, NRepr] =
        new Generic[{Nil}]:
            type Repr = NRepr
            def to(t: {Nil}): Repr = ()
            def `from`(r: Repr): {Nil} = Nil

trait Show[T]:
    def show(t: T): String

object Show:
    def apply[T](using st: => Show[T]): Show[T] = st

    witness def showUnit: Show[Unit] =
        new Show[Unit]:
            def show(u: Unit): String = "()"

    witness def showInt: Show[Int] =
        new Show[Int]:
            def show(i: Int): String = i.toString

    witness def showPair[T, U](using st: Show[T], su: Show[U]): Show[(T, U)] =
        new Show[(T, U)]:
            def show(t: (T, U)): String = s"({st.show(t._1)}, {su.show(t._2)}"

    witness def showEither[T, U](using st: Show[T], su: Show[U]): Show[Either[T, U]] =
        new Show[Either[T, U]]:
            def show(t: Either[T, U]): String =
                match t:
                case Left(t): s"Left({st.show(t)})"
                case Right(u): s"Right({su.show(u)})"

    witness def showGen[T, R](using gen: Generic.Aux[T, R], sr: => Show[R]): Show[T] =
        new Show[T]:
            def show(t: T) = sr.show(gen.to(t))

object Test extends App:
    from .ListInstances import *, witness *
    val sl = Show[List[Int]]
    assert(sl.show(List(1, 2, 3)) == "Left((1, (Left((2, (Left((3, (Right(Left(())), ()), ()), ())")
