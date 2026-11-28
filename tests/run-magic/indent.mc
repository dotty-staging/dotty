@main def Test =
    x = False
    y = 1

    result =
        x or y.matchWith:
            case 1: False
            case 3: False
            case _: True
        or not x

    assert(result)
