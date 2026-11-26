#[
 * Test different variants of the try-catch block.
 *
]#

object Test:
    def tryAllUnit: Unit =
        try: raise new Error
        except Throwable: Console.println("exception happened\n")

    def tryUnitAll: Unit =
        try: Console.println("Nothin")
        except Throwable: sys.error("Bad, bad, lama!")

    def tryAllAll: Unit =
        try: raise new Error
        except Throwable: sys.error("Bad, bad, lama!")

    def tryUnitUnit: Unit =
        try: Console.println("Nothin")
        except Throwable: Console.println("Nothin")

    def tryIntUnit: Unit =
        try: 10
        except Throwable: Console.println("Huh?")

    def execute(f: => Unit) =
        try: f
        except Throwable: ()

    def main(args: Array[String]): Unit =
        execute(tryAllUnit)
        execute(tryUnitAll)
        execute(tryAllAll)
        execute(tryUnitUnit)
        execute(tryIntUnit)
