abstract class OutPort:
    val self: Outlet
    private val _self_ : {self} = self
    override def hashCode: Int = super.hashCode

class Outlet extends OutPort

object Test:
    def main(args: Array[String]): Unit =
        myPort = Outlet()
        println(myPort.hashCode)
