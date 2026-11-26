object Test:
    def main(args: Array[String]): Unit =
        m = collection.immutable.ListMap(("x", 1))
        try: m("y")
        except NoSuchElementException as e: assert(e.getMessage() == "key not found: y")
