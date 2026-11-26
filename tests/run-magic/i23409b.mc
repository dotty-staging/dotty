class Implicit()

class Id[+A, -U](val value: A):
    def map[B](f: A => B)(using Implicit): Id[B, U] = ???  #Id(f(value))
    def flatMap[B, V <: U](f: A => Id[B, V]): Id[B, V] = f(value)
    def run: A = value

type Foo = {Foo}

case object Foo:
    def get: Id[Int, Foo] = Id(42)

type Bar = {Bar}

case object Bar:
    def inc(i: Int): Id[Int, Bar] = Id(i * 10)

def program(using Implicit) = [x for a in Foo.get for x in Bar.inc(a)]

@main def Test =
    println:
        witness val given_Implicit: Implicit = Implicit()
        program.run
