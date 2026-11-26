class C:
    class D
    val values = new Array[AnyRef](10)
    match values(0):
    case (name: D): println("NOK: " + name)  # the outer check on D's outer should not cause a NPE
    case None: println("OK")

object Test extends C, App
