object Test:
    def main(args: Array[String]) =
        one = "1"
        two = "2"
        raw = r"\n{one}\n{two}\n"
        escaped = s"\n{one}\n{two}\n"
        buggy = "\\n1\n2\n"
        correct = "\\n1\\n2\\n"
        assert(raw != escaped, "Raw strings should not be escaped.")
        assert(raw != buggy, "Raw strings after variables should not be escaped.")
        assert(raw == correct, "Raw strings should stay raw.")
