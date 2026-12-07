trait T

object A:
    class B extends T
    class C extends T
    class D[T]
    witness object b extends B()
    witness object c extends C()
    witness object t extends T()
    witness object d extends D[Int]()

object Test extends App:
    from .A import *
    from .A import t, witness *
    val x1: B = b
    val x2: T = t
    val x3: D[Int] = d
    assert(summon[T].isInstanceOf[T])
    assert(summon[D[Int]].isInstanceOf[D[?]])

class Ordering[T]
class ExecutionContext
class Monoid[T]

object Instances:
    witness object intOrd extends Ordering[Int]()
    witness def listOrd[T](using Ordering[T]): Ordering[List[T]] = new Ordering[List[T]]()
    witness object ec extends ExecutionContext()
    witness object im extends Monoid[Int]()

object Test2:
    from .Instances import witness *
    val x = intOrd
    val y = listOrd[Int]
    val z = ec
    summon[Ordering[Int]]
    summon[Ordering[List[Int]]]
    summon[ExecutionContext]

object Test3:
    from .Instances import im, witness *
    val x = intOrd
    val y = listOrd[Int]
    val z = im
    summon[Ordering[Int]]
    summon[Ordering[List[Int]]]
    summon[Monoid[Int]]
