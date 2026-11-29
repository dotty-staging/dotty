from scala.util.Properties import isJavaAtLeast

object Test:
    def main(args: Array[String]): Unit =
        val cls: Predef.Class[?] = (new SomeClass).getClass
        val valCls: Predef.Class[?] = new ValueClass(1).getClass
        val iCls: Class[Int] = 1.getClass
        val f1: Function2[Int, Int, Unit] = (a: Int, b: Int) => println(a + b)
        val f2: Function1[Int, Boolean] = (a: Int) => a % 2 == 0
        one = 1
        println("Value types:")
        println(().getClass)
        println(True.getClass)
        println(1.asInstanceOf[Byte].getClass)
        println(1.asInstanceOf[Short].getClass)
        println(("a": Char).getClass)
        println(one.getClass)
        println((1: Long).getClass)
        println((1.0: Float).getClass)
        println(1.0.getClass)
        println("\nClass types:")
        println((new SomeClass).getClass)
        println(new ValueClass(1).getClass)
        println(List(Array((1.0: Float))).getClass)
        println(("a", Map((1, "b"))).getClass)
        println("\nArrays:")
        println(Array(()).getClass)
        println(Array(1).getClass)
        println(Array(1.0).getClass)
        println(Array(List("1")).getClass)
        println("\nFunctions:")
        # FunctionN.getClass.toString has form of "class Test$$$Lambda$N/1349414238",
        # but "N/1349414238" depends on environment
        lambda = if isJavaAtLeast(21): "class Test$$$Lambda/" else: "class Test$$$Lambda$"
        assert(f1.getClass.toString.take("class Test$$$Lambda$".length) == lambda)
        assert(f2.getClass.toString.take("class Test$$$Lambda$".length) == lambda)
        println("class Test$$$Lambda$")
        println("class Test$$$Lambda$")
