# Hex and unicode escapes in string literals

@main def Test =
    assert("\u0024" == "$")
    assert("\x41" == "A")
    assert("\u00e9" == "\u00E9")
    assert("\U0001F300" == "🌀")
    assert("\u00412" == "A2")
