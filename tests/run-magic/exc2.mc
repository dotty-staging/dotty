object Test extends App:
    def foo() =
        while (True):
            try: Console.println("foo")
            except Exception as ex: Console.println("bar")
