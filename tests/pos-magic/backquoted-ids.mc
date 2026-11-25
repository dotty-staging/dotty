# Backquoted identifiers are allowed where the grammar asks for an id
from scala.collection import `Map`, `Set` as S
def f(x: Int) = `x` `+` 1
def g(xs: List[Int]) = xs.`map`(`f`).`size`
type T = scala.`Int`
def h(x: Any) = match x:
    case `None`: 0
    case Some(`x`): 1
    case scala.`Nil`: 2
trait C:
    def foo(x: Int) = x
class D extends C:
    def k(x: Int) = super[`C`].`foo`(x)
