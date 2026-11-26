object Test:
    def main(args: Array[String]) =
        assert(Some(2) == ([x1 + x2 for x1 in Some(1) for x2 = x1]))
        assert(Some(3) == ([x1 + x2 + x3 for x1 in Some(1) for x2 = x1 for x3 = x1]))
        assert(Some(4) == ([x1 + x2 + x3 + x4 for x1 in Some(1) for x2 = x1 for x3 = x1 for x4 = x1]))
        assert:
            Some(5) == ([x1 + x2 + x3 + x4 + x5 for x1 in Some(1) for x2 = x1 for x3 = x1 for x4 = x1 for x5 = x1])
        assert:
            Some(6) == ([x1 + x2 + x3 + x4 + x5 + x6 for x1 in Some(1) for x2 = x1 for x3 = x1 for x4 = x1 for x5 = x1 for x6 = x1])
        assert:
            Some(21) == ([x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + x12 + x13 + x14 + x15 + x16 + x17 + x18 + x19 + x20 + x21 for x1 in Some(1) for x2 = x1 for x3 = x1 for x4 = x1 for x5 = x1 for x6 = x1 for x7 = x1 for x8 = x1 for x9 = x1 for x10 = x1 for x11 = x1 for x12 = x1 for x13 = x1 for x14 = x1 for x15 = x1 for x16 = x1 for x17 = x1 for x18 = x1 for x19 = x1 for x20 = x1 for x21 = x1])
        assert:
            Some(22) == ([x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + x12 + x13 + x14 + x15 + x16 + x17 + x18 + x19 + x20 + x21 + x22 for x1 in Some(1) for x2 = x1 for x3 = x1 for x4 = x1 for x5 = x1 for x6 = x1 for x7 = x1 for x8 = x1 for x9 = x1 for x10 = x1 for x11 = x1 for x12 = x1 for x13 = x1 for x14 = x1 for x15 = x1 for x16 = x1 for x17 = x1 for x18 = x1 for x19 = x1 for x20 = x1 for x21 = x1 for x22 = x1])
        assert:
            Some(23) == ([x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + x12 + x13 + x14 + x15 + x16 + x17 + x18 + x19 + x20 + x21 + x22 + x23 for x1 in Some(1) for x2 = x1 for x3 = x1 for x4 = x1 for x5 = x1 for x6 = x1 for x7 = x1 for x8 = x1 for x9 = x1 for x10 = x1 for x11 = x1 for x12 = x1 for x13 = x1 for x14 = x1 for x15 = x1 for x16 = x1 for x17 = x1 for x18 = x1 for x19 = x1 for x20 = x1 for x21 = x1 for x22 = x1 for x23 = x1])
        assert:
            Some(24) == ([x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10 + x11 + x12 + x13 + x14 + x15 + x16 + x17 + x18 + x19 + x20 + x21 + x22 + x23 + x24 for x1 in Some(1) for x2 = x1 for x3 = x1 for x4 = x1 for x5 = x1 for x6 = x1 for x7 = x1 for x8 = x1 for x9 = x1 for x10 = x1 for x11 = x1 for x12 = x1 for x13 = x1 for x14 = x1 for x15 = x1 for x16 = x1 for x17 = x1 for x18 = x1 for x19 = x1 for x20 = x1 for x21 = x1 for x22 = x1 for x23 = x1 for x24 = x1])
