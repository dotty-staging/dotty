object Test:
    var implicitsCache := None

    def main(args: Array[String]): Unit =
        implicitsCache :=
            try: None
            except Exception as ex: None
