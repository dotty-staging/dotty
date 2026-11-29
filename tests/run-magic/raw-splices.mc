# Raw strings stay raw after a splice

@main def Test =
    a = "A"
    assert(r"x\n{a}\n" == "x\\nA\\n")
    assert(r"{a}\t{a}\u0041" == "A\\tA\\u0041")
    assert(r"""\n{a}\n""" == "\\nA\\n")
    assert(s"x\n{a}\n" == "x\nA\n")
    val `b\u0041` = 1  # escapes are processed again after a raw string
    assert(bA == 1)
