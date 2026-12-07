#> using options -language:experimental.modularity -source future
import scala.collection.mutable

#/ A parser combinator.
trait Combinator:
    type Self
    #/ The context from which elements are being parsed, typically a stream of tokens.
    type Context
    #/ The element being parsed.
    type Element
    #/ Parses and returns an element from `context`.
    extension (_self_ : Self) def parse(context: Context): Option[Element]
end Combinator

case class Apply[C, E](action: C => Option[E])
case class Combine[A, B](first: A, second: B)

witness def given_is_Apply_Combinator[C, E]: {_: Combinator with type Self = Apply[C, E]; type Context = C; type Element = E} =
    new Combinator:
        type Self = Apply[C, E]
        type Context = C
        type Element = E
        extension (_self_ : Apply[C, E]) def parse(context: C): Option[E] = _self_.action(context)

witness def given_is_Combine_Combinator[A: Combinator, B: ({_: Combinator with type Context = A.Context})]: {_: Combinator with type Self = Combine[A, B]; type Context = A.Context; type Element = (A.Element, B.Element)} =
    new Combinator:
        type Self = Combine[A, B]
        type Context = A.Context
        type Element = (A.Element, B.Element)
        extension (_self_ : Combine[A, B]) def parse(context: Context): Option[Element] = ???

extension [A](buf: mutable.ListBuffer[A]):
    def popFirst() =
        if buf.isEmpty: `None`
        else:
            try: Some(buf.head)
            finally: buf.remove(0)

@main def hello: Unit =
    val source = (0 `to` 10).toList
    val stream = source.to(mutable.ListBuffer)
    val n = Apply[mutable.ListBuffer[Int], Int](s => s.popFirst())
    val m = Combine(n, n)
    val r = m.parse(stream)  # error: type mismatch, found `mutable.ListBuffer[Int]`, required `?1.Context`
    val rc: Option[(Int, Int)] = r
# it would be great if this worked
