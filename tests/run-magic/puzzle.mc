# no longer a puzzler, now prints 5, 5
object Test:
    def main(args: Array[String]): Unit =
        println(if (False): 5.0 else: "5")
        x = if (False): 5.0 else: "5"
        println(x)
        z = (1: Long)
        val y: Float = z
