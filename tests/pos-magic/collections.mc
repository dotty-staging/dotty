val x = 1
val y = 2
val xs: List[Int] = [1, 2, 3]
val ps: List[(Int, String)] = [(1, "a"), (2, "b")]
def foo(a: Any, b: Any) = (a, b)

val a = [1]
val b = (1, 2)
val c = [x, y]
val t = (a, b)
val d = {1: "a", 2: "b"}
val s = {1, 2, 3}
val e = {k: v for (k, v) in ps}
val l = [x for x in xs if x > 0 if x < 10]
val u = foo(
    a,
    b,
)
(a, b)
