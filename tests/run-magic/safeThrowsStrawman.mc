from .language.experimental import erasedDefinitions

object scalax:
    class CanThrow[-E <: Exception] extends compiletime.Erased
    #[infix]# type raises[R, #[+]#E <: Exception] = CanThrow[E] ?=> R
    class Fail extends Exception
    def `raise`[E <: Exception](e: E): Nothing `raises` E = raise e

from .scalax import *
def foo(x: Boolean): Int `raises` Fail = if x: 1 else: `raise`(Fail())
def bar(x: Boolean)(using CanThrow[Fail]): Int = foo(x)
def baz: Int `raises` Exception = foo(False)

@main def Test =
    try:
        witness val given_CanThrow_Fail: CanThrow[Fail] = new CanThrow
        println(foo(True))
        println(foo(False))
    except Fail as ex: println("failed")
    try:
        witness val given_CanThrow_Exception: CanThrow[Exception] = new CanThrow
        println(baz)
    except Fail as ex: println("failed")
