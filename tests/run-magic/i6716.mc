#> using options -Werror

trait Monad[T]:
    def id: String

class Foo

object Foo:
    witness object given_Monad_Foo extends Monad[Foo]:
        def id = "Foo"

opaque type Bar = Foo

object Bar:
    witness val given_Monad_Bar: Monad[Bar] = summon[Monad[Foo]]  # was error, fixed by given loop prevention

@main def Test =
    assert(summon[Monad[Foo]].id == "Foo")
    assert(summon[Monad[Bar]].id == "Foo")
