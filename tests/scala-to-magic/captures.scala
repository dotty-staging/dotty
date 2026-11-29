import language.experimental.captureChecking
import scala.language.experimental.{captureChecking, separationChecking, pureFunctions}

class Ctx
def f(c: Ctx^): Ctx^{c} = c
def g(x: Ctx^{any}, y: Ctx^, z: Ctx^{}) = 1
def h(a: Ctx^, b: Ctx^): Ctx^{a, b} = a
object O {
  import language.experimental.captureChecking
  val x = 1
}
