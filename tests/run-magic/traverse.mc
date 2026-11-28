@main def Test =
    xs = List(1, 2, 3)
    ys = xs.traverse: x =>
        if x != 2:
            yield:
                y = x * 10
                y + 1
    assert(ys == List(11, 31))
    r = (1 `to` 3).traverse: x =>
        for z in List("a", "b"):
            yield: s"{x}{z}"
    assert(r == Vector("1a", "1b", "2a", "2b", "3a", "3b"))
    o = Some(3).traverse: x =>
        yield:
            x + 1
    assert(o == Some(4))
    m = 3.matchWith:
        case 3: "three"
        case _: "other"
    assert(m == "three")
