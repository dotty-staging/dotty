sealed trait T
object T
case class A(x: Int, y: Int) extends T
case object B extends T
sealed trait U  # U MUST NOT have a companion here!
case class C() extends U

object Test extends App:
    from scala.deriving import *
    case class AA[X >: Null <: AnyRef](x: X, y: X, z: String)
    println(summon[Mirror.ProductOf[A]].fromProduct(A(1, 2)))
    summon[Mirror.ProductOf[A]].fromProductTyped(A(1, 2))
    summon[Mirror.ProductOf[A]].fromTuple((1, 2))
    assert(summon[Mirror.SumOf[T]].ordinal(A(1, 2)) == 0)
    assert(summon[{_: Mirror.Sum with type MirroredType = T}].ordinal(B) == 1)
    match summon[Mirror.Of[A]]:
    case (m: Mirror.Product): println(m.fromProduct(A(1, 2)))
    match summon[Mirror.Of[{B}]]:
    case (m: Mirror.Product): println(m.fromProduct(EmptyTuple))
    match summon[Mirror.Of[T]]:
    case (m: Mirror.SumOf[T]): println(m.ordinal(B))
    match summon[Mirror.Of[U]]:
    case (m: Mirror.SumOf[U]): println(m.ordinal(C()))
