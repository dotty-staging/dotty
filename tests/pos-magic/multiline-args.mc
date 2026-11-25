# Arguments in parentheses that span several lines
def g(x: Any, y: Any): Int = 0

val a = g(1, locally:
    val y = 1
    y
)

val b = g((y: Int) =>
    val z = y
    z
, 2)

val c = g(1, locally:
    match a:
    case 1: "one"
    case _: "other"
)

val d = g(y = locally:
    val y = 1
    y
, x = 1)

val e =
    g(1, locally:
        val y = 1
        y
    ).toString
