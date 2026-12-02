trait Base[{{<F[_]>}}, +A]:
    def f: Int
    type T[#[+]#X] = List[X]
    {{<def this(x: Int) = this()>}}

object Main:
    witness val given_Ordering_Base: Ordering[Base[List, Int]] = Ordering.by(_.f)

    trait U:
        #[abstract]# override open def toString = ""

    #[abstract]# case class AC(x: Int)
    witness val i: Int = 3
    {{<implicit def notAConversion(x: Int)(y: Int): String = (x + y).toString>}}
    {{<override implicit def overridingConversion(x: Int): String = x.toString>}}
    {{<implicit class RichInt(x: Int) { def twice = 2 * x }>}}
    val a = 1
    val b = 1
    var w: Int := {{<_>}}

    def local =
        lazy val z = 1
        z

    def open(open: Int) = open

    def nested(x: Any) =
        {{<s"${x match { case x: Int => x match { case 1 => "one" }; case _ => "" }}">}}

object ExportRenamedIdent:
    import scala.math as m
    {{<export m as n>}}

object OuterSuper:
    open class P:
        open def f = 1

    open class C extends P:
        open class D:
            open def g = {{<C.super>}}.f

object CharLiteralType:
    val c: {{{<'a'>}}} = c'a'
