#scalajs: --skip
from java.util.concurrent import Semaphore

object Repro:
    case object DFBit
    class DFError extends Exception("")
    class DFType[+T](val value: T | DFError) extends AnyVal

    def asIR(dfType: DFType[{DFBit}]): {DFBit} =
        match dfType.value:
        case (dfTypeIR: {DFBit}): dfTypeIR
        case (err: DFError): raise new DFError

    object Holder:
        val s = new Semaphore(1, False)

        lazy val Bit =
            s.release()
            new DFType[{DFBit}](DFBit)

    @main def Test =
        a =
            new Thread():
                override def run(): Unit =
                    Holder.s.acquire()
                    x = Holder.Bit.value
                    assert(x.isInstanceOf[{DFBit}])
                    println("Success")

        b =
            new Thread():
                override def run(): Unit =
                    Holder.s.acquire()
                    x = Holder.Bit.value
                    assert(x.isInstanceOf[{DFBit}])
                    println("Success")

        a.start()
        b.start()
        a.join(300)
        b.join(300)
