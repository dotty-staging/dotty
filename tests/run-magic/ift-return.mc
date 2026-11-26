trait A:
    val x: Int

trait Ctx:
    type T
    val x: T
    val y: T

def f(x: Boolean): A ?=> (c: Ctx) ?=> (Int, c.T) =
    if x: return (summon[A].x, summon[Ctx].x)
    (summon[A].x, summon[Ctx].y)

@main def Test =
    witness object given_A extends A:
        val x = 22

    witness object given_Ctx extends Ctx:
        type T = String
        val x = "abc"
        val y = "def"

    println(f(True))
    println(f(False))
