object P:
    class C:
        #[protected]# def f(): Int = 22

object Q:
    class D extends P.C:
        class Inner:
            inline def g() = f()

object Test extends App:
    from .Q import *
    val d = new D
    val i = new d.Inner
    val x = i.g()
    assert(x == 22)
