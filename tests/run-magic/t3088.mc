from .collection.mutable import *

object Test:
    def main(args: Array[String]): Unit =
        b = new ListBuffer[Int]
        b += 1
        b ++= b
