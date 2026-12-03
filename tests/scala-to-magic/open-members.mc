open class C(open val p: Int, var q: Int, r: Int, private val s: Int):
    open def f(x: Int) = x + 1
    open val v = 1
    open lazy val lv = 2
    var w := 3
    def fin = 4
    private def priv = 5
    #[protected]# open def prot = 7
    inline def inl = 8
    def abs: Int
    val absVal: Int
    override open def toString = "C"
    witness val iv: Int = 9
    witness val given_Int: Int = 10
    @deprecated open def annotated = 11

    open def block =
        def local = 12
        x = 13
        local + x

trait T:
    open def t = 1
    open val tv = 2
    def abs: Int

abstract class A:
    open def a = 1

class F(val p: Int):
    def f = 1

sealed class S:
    def s = 1

case class K(x: Int):
    def k = 1

object O:
    def o = 1

    open class Inner(open val i: Int):
        open def inner = 1

enum E:
    case A, B
    def e = 1

private class P:
    def p = 1

object Outer:
    private[Outer] class Q:
        def q = 1

def local =
    class L:
        def l = 1

        class Nested:
            def n = 1

    new T:
        override def t = 2
