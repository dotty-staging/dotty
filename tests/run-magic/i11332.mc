# scalajs: --skip
from scala.language import unsafeNulls
from java.lang.invoke import *
from .MethodType import methodType

class Foo:
    def neg(x: Int): Int = -x
    def rev(s: String): String = s.reverse
    def over(l: Long): String = "long"
    def over(i: Int): String = "int"
    def unit(s: String): Unit = ()
    def obj(s: String): Object = s

object Test:
    def main(args: Array[String]): Unit =
        l = MethodHandles.lookup()
        _self_ = new Foo
        mhNeg = l.findVirtual(classOf[Foo], "neg", methodType(classOf[Int], classOf[Int]))
        mhRev = l.findVirtual(classOf[Foo], "rev", methodType(classOf[String], classOf[String]))
        mhOverL = l.findVirtual(classOf[Foo], "over", methodType(classOf[String], classOf[Long]))
        mhOverI = l.findVirtual(classOf[Foo], "over", methodType(classOf[String], classOf[Int]))
        mhUnit = l.findVirtual(classOf[Foo], "unit", methodType(classOf[Unit], classOf[String]))
        mhObj = l.findVirtual(classOf[Foo], "obj", methodType(classOf[Any], classOf[String]))
        assert(-42 == (mhNeg.invokeExact(_self_, 42): Int))
        assert(-33 == (mhNeg.invokeExact(_self_, 33): Int))
        assert("oof" == (mhRev.invokeExact(_self_, "foo"): String))
        assert("rab" == (mhRev.invokeExact(_self_, "bar"): String))
        assert("long" == (mhOverL.invokeExact(_self_, (1: Long)): String))
        assert("int" == (mhOverI.invokeExact(_self_, 1): String))
        assert(-3 == (id(mhNeg.invokeExact(_self_, 3)): Int))
        expectWrongMethod(mhNeg.invokeExact(_self_, 4))
        (mhUnit.invokeExact(_self_, "hi"): Unit)
        ()  # explicit block
        val hi2: Unit = mhUnit.invokeExact(_self_, "hi2")
        assert((()) == hi2)
        def hi3: Unit = mhUnit.invokeExact(_self_, "hi3")
        assert((()) == hi3)
        mhObj.invokeExact(_self_, "any")
        ()  # explicit block
        any2 = mhObj.invokeExact(_self_, "any2")
        assert("any2" == any2)
        def any3 = mhObj.invokeExact(_self_, "any3")
        assert("any3" == any3)
        # Needs JDK 9+
        # val mhCL = l.findStatic(classOf[ClassLoader], "getPlatformClassLoader", methodType(classOf[ClassLoader]))
        # assert(null != (mhCL.invoke(): ClassLoader))
        # assert(null != (mhCL.invoke().asInstanceOf[ClassLoader]: ClassLoader))
        # assert(null != (mhCL.invokeExact(): ClassLoader))
        # assert(null != (mhCL.invokeExact().asInstanceOf[ClassLoader]: ClassLoader))

        expectWrongMethod:  # explicit chain method call
            l.findVirtual(classOf[Foo], "neg", methodType(classOf[Int], classOf[Int])).invokeExact(_self_, 3)

        res4 =  # explicit chain method call
            (l.findVirtual(classOf[Foo], "neg", methodType(classOf[Int], classOf[Int])).invokeExact(_self_, 4): Int)

        assert(-4 == res4)

    def id[T](x: T): T = x

    def expectWrongMethod(op: => Any) =
        try:
            op
            raise new AssertionError("expected operation to fail but it didn't")
        except WrongMethodTypeException as expected: ()
