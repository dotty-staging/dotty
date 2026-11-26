object Test:
    def main(args: Array[String]): Unit =
        object Weekdays extends Enumeration:
            val Mon = Value
            val Tue = Value
            val Wed = Value
            val Thu = Value
            val Fri = Value
            val Sat = Value
            val Sun = Value

        println(Weekdays.Mon.toString)
