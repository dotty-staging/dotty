object Test extends App:
    def test(f: () => Int) =
        x = f()
        5

    println:
        test: () =>
            println("hi there")
            0
