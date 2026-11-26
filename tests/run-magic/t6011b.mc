object Test extends App:
    var cond := True

    # should not generate a switch
    def f(ch: Char): Int =
        match ch:
        case "a" if cond: 1
        case "z" | "a": 2

    println(f("a") + f("z"))  # 3
