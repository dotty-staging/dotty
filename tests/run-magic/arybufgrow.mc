from scala.collection.mutable import *

object Test extends App:
    val buf = new ArrayBuffer[String]
    for i in List.range(0, 1000): buf += "hello"
    Console.println("1000 = " + buf.length)
