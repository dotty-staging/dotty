from java.io import OutputStream, PrintStream

trait T:
    val text: String

    val stream =
        new PrintStream(new OutputStream:
            def write(b: Int) = if b != 13: #[ this filters out \r on Windows ]# Console.println(s"text: {b}")
        ):
            override def println(x: Any) = ???

@main def Test =
    t =
        new T:
            val text = "hello"

    t.stream.write(22)
    t.stream.println("A")
