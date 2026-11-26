# https://github.com/scala/scala3/issues/13334
trait DFC

witness val given_DFC: DFC =
    new DFC:
        pass

trait TC

object TC:
    def foo()(using DFC): Unit = ()

    inline witness def given_TC(using DFC): TC =
        new TC:
            foo()

class Foo(using DFC):
    summon[TC]

@main def Test() =
    top = new Foo
