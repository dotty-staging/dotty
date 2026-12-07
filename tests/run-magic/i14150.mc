from scala.deriving import Mirror
from scala.util import NotGiven
from scala.compiletime import constValue

trait GetConstValue[T]:
    type Out
    def get: Out

object GetConstValue:
    type Aux[T, O] = {_: GetConstValue[T] with type Out = O}

    inline witness def value[T <: Singleton](using ev: NotGiven[T <:< Tuple]): GetConstValue.Aux[T, T] =
        out = constValue[T]
        new GetConstValue[T]:
            type Out = T
            def get: Out = out

    witness object empty extends GetConstValue[EmptyTuple]:
        type Out = EmptyTuple
        def get: Out = EmptyTuple

    witness def nonEmpty[H, HRes, Tail <: Tuple, TRes <: Tuple](using head: GetConstValue.Aux[H, HRes], tail: GetConstValue.Aux[Tail, TRes]): GetConstValue.Aux[H *: Tail, HRes *: TRes] =
        new GetConstValue[H *: Tail]:
            type Out = HRes *: TRes
            def get: Out = head.get *: tail.get

trait MirrorNamesDeriver[T]:
    type Derived <: Tuple
    def `derive`: Derived

object MirrorNamesDeriver:
    witness def mirDeriver[T, ElemLabels <: NonEmptyTuple](using mir: {_: Mirror.SumOf[T] with type MirroredElemLabels = ElemLabels}, ev: GetConstValue.Aux[ElemLabels, ElemLabels]): {_: MirrorNamesDeriver[T] with type Derived = ElemLabels} =
        new MirrorNamesDeriver[T]:
            type Derived = ElemLabels
            def `derive`: ElemLabels = ev.get

    def `derive`[T](using d: MirrorNamesDeriver[T]): d.Derived = d.`derive`

sealed trait SuperT
case class SubT1(int: Int) extends SuperT
case class SubT2(str: String, dbl: Double, bool: Boolean) extends SuperT

@main def Test =
    # Works when type parameters are set explicitly
    successfulLabels = MirrorNamesDeriver.mirDeriver[SuperT, ({"SubT1"}, {"SubT2"})].`derive`
    println(successfulLabels)
    assert(successfulLabels == ("SubT1", "SubT2"))
    # Fails when type parameters are inferred
    failedLabels = MirrorNamesDeriver.`derive`[SuperT]
    println(successfulLabels)
    assert(failedLabels == ("SubT1", "SubT2"))
