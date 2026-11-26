class Mix extends Foo, Bar:
    f

trait T

trait Foo:
    class I extends T
    def f: I
    f

trait Bar:
    type I >: Null <: T
    def f: I = None
    f
    def gobble: I = None

object Test extends App:
    new Mix
