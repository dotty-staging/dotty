object Test:
    def main(args: Array[String]): Unit =
        var run := False

        one =
            local:
                run := True
                1
            .asInstanceOf[Int]

        assert(run)
