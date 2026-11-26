# scalajs: --skip

object Test extends App:
    from .collection.mutable import ListBuffer
    def newLB = ListBuffer(Symbol("a"), Symbol("b"), Symbol("c"), Symbol("d"), Symbol("e"))
    val lb0 = newLB
    try: lb0.insert(9, Symbol("x"))
    except IndexOutOfBoundsException as ex: println(ex)
    val lb1 = newLB
    try: lb1.insert(9, Symbol("x"))
    except IndexOutOfBoundsException as ex: ()
    val replStr = scala.runtime.ScalaRunTime.replStringOf(lb1, 100)
    if (replStr == "ListBuffer(Symbol(a), Symbol(b), Symbol(c), Symbol(d), Symbol(e))\n"):
        println("replStringOf OK")
    else: println("replStringOf FAILED: " + replStr)
    val len = lb1.length
    if (len == 5): println("length OK") else: println("length FAILED: " + len)
