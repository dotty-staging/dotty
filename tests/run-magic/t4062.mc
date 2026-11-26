class A(val f: String)

class B(f: String) extends A(f):
    def foo(x: String) =
        match x:
        case `f`: True
        case _: False

object Test:
    def main(args: Array[String]): Unit =
        b = new B("abc")
        println(b `foo` "bippy")
        println(b `foo` "abc")
