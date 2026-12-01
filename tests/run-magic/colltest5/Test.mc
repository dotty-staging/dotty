from .Predef import augmentString as _, wrapString as _, *
from scala.reflect import ClassTag
from .caps.unsafe import unsafeAssumeSeparate

object Test:
    from .colltest5.strawman.collections import *
    from .CollectionStrawMan5 import *, witness *

    def seqOps(xs: Seq[Int]) =  # try with Seq[Int]^{any}
        val strPlusInt: (String, Int) => String = _ + _
        val intPlusStr: (Int, String) => String = _ + _
        val isEven: Int => Boolean = _ % 2 == 0
        val isNonNeg: Int => Boolean = _ > 0
        val flips: Int => List[Int] = x => Cons(x, Cons(-x, Nil))
        x1 = xs.foldLeft("")(strPlusInt)
        val y1: String = x1
        x2 = xs.foldRight("")(intPlusStr)
        val y2: String = x2
        x3 = xs.indexWhere(isEven)
        val y3: Int = x3
        x4 = xs.head
        val y4: Int = x4
        x5 = xs.to(List)
        val y5: List[Int] = x5
        val (xs6, xs7) = xs.partition(isEven)
        val ys6: Seq[Int] = xs6
        val ys7: Seq[Int] = xs7
        xs8 = xs.drop(2)
        val ys8: Seq[Int] = xs8
        xs9 = xs.map(isNonNeg)
        val ys9: Seq[Boolean] = xs9
        xs10 = xs.flatMap(flips)
        val ys10: Seq[Int] = xs10
        xs11 = xs ++ xs
        val ys11: Seq[Int] = xs11
        xs12 = xs ++ Nil
        val ys12: Seq[Int] = xs12
        xs13 = Nil ++ xs
        val ys13: Seq[Int] = xs13
        xs14 = xs.++[Any](Cons("a", Nil))  # !!!
        val ys14: Seq[Any] = xs14
        xs15 = xs.zip(xs9)
        val ys15: Seq[(Int, Boolean)] = xs15
        xs16 = xs.reverse
        val ys16: Seq[Int] = xs16
        println("-------")
        println(x1)
        println(x2)
        println(x3)
        println(x4)
        println(x5)
        println(xs6)
        println(xs7)
        println(xs8)
        println(xs9)
        println(xs10)
        println(xs11)
        println(xs12)
        println(xs13)
        println(xs14)
        println(xs15)
        println(xs16)

    def viewOps(xs: View[Int]^) =
        val strPlusInt: (String, Int) => String = _ + _
        val intPlusStr: (Int, String) => String = _ + _
        val isEven: Int => Boolean = _ % 2 == 0
        val isNonNeg: Int => Boolean = _ > 0
        val flips: Int => List[Int] = x => Cons(x, Cons(-x, Nil))
        x1 = xs.foldLeft("")(strPlusInt)
        val y1: String = x1
        x2 = xs.foldRight("")(intPlusStr)
        val y2: String = x2
        x3 = xs.indexWhere(isEven)
        val y3: Int = x3
        x4 = xs.head
        val y4: Int = x4
        x5 = xs.to(List)
        val y5: List[Int] = x5
        val (xs6, xs7) = xs.partition(isEven)
        val ys6: View[Int]^{xs6, isEven} = xs6
        val ys7: View[Int]^{xs7, isEven} = xs7
        val (xs6a, xs7a) = xs.partition(_ % 2 == 0)
        val ys6a: View[Int]^{xs6} = xs6
        val ys7a: View[Int]^{xs7} = xs7
        xs8 = xs.drop(2)
        val ys8: View[Int]^{xs8} = xs8
        xs9 = xs.map(isNonNeg)
        val ys9: View[Boolean]^{xs9} = xs9
        xs10 = xs.flatMap(flips)
        val ys10: View[Int]^{xs10} = xs10
        xs11 = unsafeAssumeSeparate(xs ++ xs)
        val ys11: View[Int]^{xs11} = xs11
        xs12 = xs ++ Nil
        val ys12: View[Int]^{xs12} = xs12
        xs13 = Nil ++ xs
        val ys13: List[Int] = xs13
        xs14 = xs ++ Cons("a", Nil)
        val ys14: View[Any]^{xs14} = xs14
        xs15 = unsafeAssumeSeparate(xs.zip(xs9))
        val ys15: View[(Int, Boolean)]^{xs15} = xs15
        println("-------")
        println(x1)
        println(x2)
        println(x3)
        println(x4)
        println(x5)
        println(xs6.to(List))
        println(xs7.to(List))
        println(xs8.to(List))
        println(xs9.to(List))
        println(xs10.to(List))
        println(xs11.to(List))
        println(xs12.to(List))
        println(xs13.to(List))
        println(xs14.to(List))
        println(xs15.to(List))

    def stringOps(xs: String) =
        ops = StringOps(xs)
        x1 = ops.foldLeft("")(_ + _)
        val y1: String = x1
        x2 = ops.foldRight("")(_ + _)
        val y2: String = x2
        x3 = ops.indexWhere(_ % 2 == 0)
        val y3: Int = x3
        x4 = ops.head
        val y4: Int = x4
        x5 = ops.to(List)
        val y5: List[Char] = x5
        val (xs6, xs7) = ops.partition(_ % 2 == 0)
        val ys6: String = xs6
        val ys7: String = xs7
        xs8 = ops.drop(2)
        val ys8: String = xs8
        xs9 = ops.map(_ + 1)
        val ys9: Seq[Int] = xs9
        xs9a = ops.map(_.toUpper)
        val ys9a: String = xs9a
        xs10 = ops.flatMap((x: Char) => s"{x},{x}")
        val ys10: String = xs10
        xs11 = ops ++ xs
        val ys11: String = xs11
        xs11a = ops ++ List[Char]("x", "y")  # Cons('x', Cons('y', Nil))
        val ys11a: String = xs11a
        xs12 = ops ++ Nil
        val ys12: String = xs12
        xs13 = Nil ++ ops.iterator
        val ys13: List[Char] = xs13
        xs14 = ops ++ Cons("xyz", Nil)
        val ys14: Seq[Any] = xs14
        xs15 = ops.zip(xs9)
        val ys15: Seq[(Char, Int)] = xs15
        println("-------")
        println(x1)
        println(x2)
        println(x3)
        println(x4)
        println(x5)
        println(xs6)
        println(xs7)
        println(xs8)
        println(xs9)
        println(xs9a)
        println(xs10)
        println(xs11)
        println(xs11a)
        println(xs12)
        println(xs13)
        println(xs14)
        println(xs15)

    def main(args: Array[String]) =
        ints = Cons(1, Cons(2, Cons(3, Nil)))
        intsBuf = ints.to(ArrayBuffer)
        intsListBuf = ints.to(ListBuffer)
        intsView = ints.view
        seqOps(ints)
        seqOps(intsBuf)
        seqOps(intsListBuf)
        viewOps(intsView)
        stringOps("abc")
