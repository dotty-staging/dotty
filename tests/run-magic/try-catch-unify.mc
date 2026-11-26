from .util import *
from .control.Exception import *

object Test:
    def main(args: Array[String]): Unit =
        println(catching(classOf[NumberFormatException]) `withTry` ("Hi".toDouble))
        println(catching(classOf[NumberFormatException]) `withTry` ("5.5".toDouble))
        try: catching(classOf[NumberFormatException]) `withTry` (sys.error("O NOES"))
        except Throwable as t: println(t.getMessage)
        println(nonFatalCatch `withTry` ("Hi".toDouble))
