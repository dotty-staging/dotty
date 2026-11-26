from java.io import OutputStream

# System.err is ostensibly final but cannot be inlined
object Test:
    def main(args: Array[String]): Unit =
        oldErr = System.err
        System.setErr(None)  # setOut(null) confuses the testing framework...
        a = () => foo(oldErr)
        a()

    def foo(err: OutputStream): Unit = err.write(0)
