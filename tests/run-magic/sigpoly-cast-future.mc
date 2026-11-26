#> using options -source future
# scalajs: --skip

from java.lang.invoke import *

object Test:
    def main(args: Array[String]): Unit =
        mh = MethodHandles.identity(classOf[String])
        val a: String = (mh.invokeExact("a"): String)
        assert(a == "a")
        # the cast does not affect the call's signature, which is (String)Object
        try:
            val b: String = mh.invokeExact("b").asInstanceOf[String]  # warn
            raise AssertionError("expected WrongMethodTypeException")
        except WrongMethodTypeException: ()
