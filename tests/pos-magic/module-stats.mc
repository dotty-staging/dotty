# Module statements: derive and self definitions
trait Show[T]
object Show:
    def derived[T]: Show[T] = ???

case class C(a: Int):
    """A class with a self type"""
    val self: Serializable
    derive CanEqual, Show
    def f = 1

enum Color:
    derive CanEqual
    case Red, Green

trait T:
    val self: C
    def g = self.f

object O:
    val x =
        new Serializable:
            val self: Serializable
            def f = 2

class IO extends scala.caps.SharedCapability:
    def print(s: String) = ()
val io = IO()
val fs = IO()
val net = IO()

class U(out: IO^):
    uses io, fs.rd initially
    val self: U
    uses net
    def run() = io.print("hi")
