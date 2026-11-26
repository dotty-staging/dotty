def runAsRight[T](execute: => T): Either[String, T] = Right(execute)

@main def Test =
    [() for _ in runAsRight(println("Printed for both versions")) for _ = println(s"Printed only with 3.7.4")]
