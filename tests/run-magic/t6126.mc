trait LogLevelType

object Test:
    type LogLevel = Int & LogLevelType
    val ErrorLevel = 1.asInstanceOf[Int & LogLevelType]
    def main(args: Array[String]): Unit = List(ErrorLevel, ErrorLevel)
