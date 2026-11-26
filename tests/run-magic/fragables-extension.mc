trait Frag
case class IntFrag(x: Int) extends Frag
case class StringFrag(x: String) extends Frag

trait Fragable[T]:
    extension (x: T) def toFrags: List[Frag]

witness val given_Fragable_Int: Fragable[Int] = x => List(IntFrag(x))
witness val given_Fragable_String: Fragable[String] = x => List(StringFrag(x))
witness def given_Fragable_List[A: Fragable]: Fragable[List[A]] = x => x.flatMap(_.toFrags)
witness val given_Fragable_EmptyTuple: Fragable[EmptyTuple] = x => Nil

witness def given_Fragable_*:[A: Fragable, B <: Tuple: Fragable]: Fragable[A *: B] =
    x => x.head.toFrags ++ x.tail.toFrags

def f[T: Fragable](x: T) = println(s"got: {x.toFrags.mkString(", ")}")

@main def Test =
    f(1)
    f("abc")
    f(List(1, 2, 3))
    f(1, "a", List("c", "d"))
