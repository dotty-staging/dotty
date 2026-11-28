# scalajs: --skip

# from https://github.com/rickynils/scalacheck/issues/290
from scala.concurrent import *
from scala.concurrent.duration import *
from java.util.concurrent import Executors

object Test:
    from .ExecutionContext.Implicits import global
    val x = Await.result(Future(1), 1000.seconds)
    def main(args: Array[String]) = println(x)
