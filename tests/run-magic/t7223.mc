class D(val a: () => Int => () => Any):
    a()(0)()

object Crash extends D(() =>
    (x: Int) =>
        () =>
            new AnyRef:
                println(x.toString)
)

object Test extends App:
    Crash
