from scala.compiletime import error

object BadFilters:
    inline def withFilter(f: Int => Boolean): {BadFilters} = error("Unexpected withFilter call")
    def foreach(f: Int => Unit): Unit = f(42)

@main def Test =
    for (x: Int) in BadFilters: println(x)
    for (witness _: Int) in BadFilters: println(summon[Int])
