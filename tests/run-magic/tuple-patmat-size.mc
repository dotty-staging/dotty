object Test:
    def main(args: Array[String]) =
        x2 = ("a", 2)
        x3 = ("a", 2, "c")
        x4 = ("a", 2, "c", 3)
        x5 = ("a", 2, "c", 3, "e")
        x21 = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21)
        x22 = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22)
        x23 = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
        x24 = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24)
        match (x2: Any):
        case (a2, b2):
            assert(a2 == "a")
            assert(b2 == 2)
        case (a3, b3, c3): ???
        case _: ???
        match (x2: Any):
        case (a3, b3, c3): ???
        case (a2, b2):
            assert(a2 == "a")
            assert(b2 == 2)
        case _: ???
        match (x3: Any):
        case (a2, b2): ???
        case (a3, b3, c3):
            assert(a3 == "a")
            assert(b3 == 2)
            assert(c3 == "c")
        match (x3: Any):
        case (a3, b3, c3):
            assert(a3 == "a")
            assert(b3 == 2)
            assert(c3 == "c")
        case (a2, b2): ???
        match (x4: Any):
        case (a3, b3, c3): ???
        case (a4, b4, c4, d4):
            assert(a4 == "a")
            assert(b4 == 2)
            assert(c4 == "c")
            assert(d4 == 3)
        match (x4: Any):
        case (a4, b4, c4, d4):
            assert(a4 == "a")
            assert(b4 == 2)
            assert(c4 == "c")
            assert(d4 == 3)
        case (a3, b3, c3): ???
        match (x5: Any):
        case (a4, b4, c4, d4): ???
        case (a5, b5, c5, d5, e5):
            assert(a5 == "a")
            assert(b5 == 2)
            assert(c5 == "c")
            assert(d5 == 3)
            assert(e5 == "e")
        match (x5: Any):
        case (a5, b5, c5, d5, e5):
            assert(a5 == "a")
            assert(b5 == 2)
            assert(c5 == "c")
            assert(d5 == 3)
            assert(e5 == "e")
        case (a4, b4, c4, d4): ???
        match (x21: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21):
            assert(e1 == 1)
            assert(e21 == 21)
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20):
            ???
        match (x21: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20):
            ???
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21):
            assert(e1 == 1)
            assert(e21 == 21)
        match (x22: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22):
            assert(e1 == 1)
            assert(e22 == 22)
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21):
            ???
        match (x22: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21):
            ???
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22):
            assert(e1 == 1)
            assert(e22 == 22)
        match (x23: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23):
            assert(e1 == 1)
            assert(e23 == 23)
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22):
            ???
        match (x23: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22):
            ???
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23):
            assert(e1 == 1)
            assert(e23 == 23)
        match (x24: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24):
            assert(e1 == 1)
            assert(e24 == 24)
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23):
            ???
        match (x24: Any):
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23):
            ???
        case (e1, e2, e3, e4, e5, e6, e7, e8, e9, e10, e11, e12, e13, e14, e15, e16, e17, e18, e19, e20, e21, e22, e23, e24):
            assert(e1 == 1)
            assert(e24 == 24)
