from scala.language.experimental import pureFunctions
open class Ctx
def f(c: Ctx^): Ctx^{c} = c
def g(x: Ctx^{any}, y: Ctx^, z: Ctx^{}) = 1
def h(a: Ctx^, b: Ctx^): Ctx^{a, b} = a

object O:
    val x = 1
