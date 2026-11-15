def ok(x: Int) = x > 0

def syms(xss: List[List[Int]]) =
    [x
    for xs in xss.toSet
    for x in xs.filter: x =>
        ok(x)
        and x != 1
        and x != 2
    if ok(x)
    ]
