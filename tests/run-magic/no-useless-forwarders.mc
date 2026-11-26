#> using options -Xmixin-force-forwarders:false
# scalajs: --skip

trait A:
    def foo(a: Int): Int = a
    def bar(a: Int): Int

trait B:
    def bar(a: Int): Int = a

object Test extends A, B:
    def main(args: Array[String]) =
        assert(
            not self.getClass.getDeclaredMethods.exists((x: java.lang.reflect.Method) => x.getName == "foo"),
            "no forwarder is needed here"
        )
        assert(
            not self.getClass.getDeclaredMethods.exists((x: java.lang.reflect.Method) => x.getName == "bar"),
            "no forwarder is needed here"
        )
