object Test:
    def main(args: Array[String]): Unit =
        var flag := True

        def it =
            flag := False
            Iterator(2)

        flat = (Iterator(Iterator(1)) ++ Iterator(it)).flatten
        assert(flag)
