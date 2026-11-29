from java.lang.reflect import Modifier

object Test:
    def main(args: Array[String]): Unit =
        l =
            List(new Car, new Volvo, Car, Car.car).map(_.getClass).map: cls =>
                s"{Modifier.toString(cls.getModifiers)} {cls}"

        println(l.mkString("\n"))
