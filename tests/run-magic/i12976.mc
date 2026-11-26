# scalajs: --skip

case class A(s: String)

class B:
    def b1[X](str: String): String = str
    def b2[X](str: String): X = None.asInstanceOf[X]

object Test:
    def main(args: Array[String]): Unit =
        a = A("aaa")
        b = new B
        # no error
        match a:
        case A(s): b.b1(s)
        # no error if add explicit type param
        match a:
        case A(s): b.b2[Boolean](s)
        # scala.MatchError: A(aaa)
        try:
            match a:
            case A(s): b.b2(s)
            assert(False)
        except NullPointerException as ex: ()
        # OK
