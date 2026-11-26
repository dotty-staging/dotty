from scala.collection.immutable import *

object Test:
    def main(args: Array[String]): Unit =
        var words :=
            "a" :: "b" :: "cd" :: "de" :: "fg" :: "ef" :: "gh" :: "jk" :: "hj" :: "kl" :: "lm" :: "mn" :: Nil

        val q0: Set[String] = HashSet[String]() ++ words
        q1 = q0.filter(w => False)
        q2 = q1.filter(w => False)
        Console.println("q0 = " + q0.toList.sorted)
        Console.println("q1 = " + q1 + " " + q1.size)
        Console.println("q2 = " + q2 + " " + q2.size)
