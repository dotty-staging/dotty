from java.util.function import Consumer

object Test:
    def f(): Unit = assert(False)
    def f(x: Int): Unit = assert(False)
    def f(x: String): Unit = ()
    def foo(c: Consumer[String]) = c.accept("")
    def bar(c: String => Unit) = c("")

    def main(args: Array[String]) =
        foo(f)
        bar(f)
