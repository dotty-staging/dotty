abstract class B:
    def unapply(arg: A) =
        println("Unapply from B")
        True

case class A()
object A extends B

object Test extends App:
    println("Test")
    match A():
    case A(): println("done")
