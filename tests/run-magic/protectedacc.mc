#############################################################################
# Test Java interaction with scala inner classes
#############################################################################

from java.io import BufferedReader, File, FileWriter, InputStreamReader

object Test:
    """ The entry point of this test. It has to come first,
        before the package declarations. The parser wouldn't want it
        any other way.
    """
    def main(args: Array[String]): Unit =
        b = new p.b.B
        c = new b.C
        c.m
        ji = new p.b.JavaInteraction(Array("a", "b", "c"))
        (new ji.Inner).m
        (new p.b.OuterObj.Inner).m

object p:
    object a:
        class A:
            #[protected]# val x = 10
            #[protected]# def meth1(x: Int) = x + 1
            #[protected]# def meth1(x: Double) = x + 1.1
            #[protected]# def meth2(x: Int)(y: String) = y + (x - 1)
            #[protected]# def meth3 = Array(1, 2)
            #[protected]# def f[a](x: a) = x
            def getA: {self} = self

        trait HighlighterXXX:
            """ Test type members"""
            type Node
            #[protected]# def highlight(node: Node): Unit

        abstract class PolyA[a]:
            """ Test type parameters"""
            #[protected]# def m(x: a): Unit

            class B:
                trait Node:
                    def s: String = ""

                #[protected]# def tie(x: Node): Unit =
                    x.s
                    ()

        class Global:
            """ bug 853, longer path members"""
            abstract class Tree

        trait HasNSC:
            trait GlobalExt extends Global
            val global: GlobalExt
            from .global import *
            #[protected]# def doTyped(tree: Tree): Tree = tree
            def mkTree: Tree
            doTyped(mkTree)

    object b:
        from .a import *

        class B extends A:
            """ Test interaction with Scala inherited methods and currying."""
            class C:
                def m =
                    Console.println(x)
                    Console.println("meth1(1) = " + meth1(1))
                    Console.println("meth1(1.0) = " + meth1(1.0))
                    # test accesses from closures
                    for x in 1 `until` 3: Console.println("meth2(1)(1) = " + meth2(1)("prefix: "))
                    Console.println("meth3 = " + meth3.getClass)
                    inc = meth2(1)
                    Console.println("100 = " + inc("10"))
                    Console.println("id(1) = " + f(1))
                    Console.println("id('a') = " + f("a"))
                    getA.x

        class JavaInteraction(arr: Array[Char]) extends java.io.CharArrayReader(arr):
            """ Test interaction with Java inherited protected fields."""
            class Inner:
                def m =
                    Console.println("count before: " + count)
                    count := count + 1
                    Console.println("count after: " + count)

        object OuterObj extends p.a.A:
            """ Test interaction when outer is an object."""
            class Inner:
                def m =
                    Console.println(x)
                    Console.println("meth1(1) = " + meth1(1))
                    Console.println("meth2(1)(1) = " + meth2(1)("1"))
                    inc = meth2(1)
                    Console.println("100 = " + inc("10"))
                    getA.x

        trait ScalaAutoEditXXX extends HighlighterXXX:
            trait NodeImpl:
                def _self_ : Node
                highlight(_self_)

        abstract class X[T] extends PolyA[T]:
            trait Inner extends self.B:
                def _self_ : T
                def self2: Node
                def getB: Inner
                m(_self_)

                trait InnerInner:
                    val g = getB
                    g.tie(self2.asInstanceOf[g.Node])

        trait ScalaTyperXXX extends HasNSC:
            val global: GlobalExt
            from .global import *

            trait XXX:
                def foo(tree: Tree) = doTyped(tree)
