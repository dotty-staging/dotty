object Test:
    def main(args: Array[String]): Unit =
        Console.println("false < false = " + (False < False))
        Console.println("false < true = " + (False < True))
        Console.println("true < false = " + (True < False))
        Console.println("true < true = " + (True < True))
