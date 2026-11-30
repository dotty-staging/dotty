# Escapes in `s` and `f` strings are processed once, by the Magic scanner

@main def Test =
    x = 1
    assert(s"\\TILT\\" == "\\TILT\\")
    assert(s"a\tb{x}" == "a\tb1")
    assert(s"\x41{x}\U0001F300" == "A1\U0001F300")
    assert(f"\\n{x}%d\u0041" == "\\n1A")
    assert(f"{x}%5.2f\a" == f"{x}%5.2f\u0007")
