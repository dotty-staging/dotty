object Test:
    def main(args: Array[String]): Unit =
        println(Obj.myFinalVar)
        Obj.myFinalVar := True
        println(Obj.myFinalVar)
        o = new Cls
        println(o.myFinalVar)
        o.myFinalVar := True
        println(o.myFinalVar)

object Obj:
    var myFinalVar: Boolean := False

class Cls:
    var myFinalVar: Boolean := False
