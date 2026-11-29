object Test extends App:
    def intSwitch(x: Int) =
        match x:
        case 0: "zero"
        case 1: "one"
        case _: "many"

    println(intSwitch(0))
    println(intSwitch(1))
    println(intSwitch(10))

    def charSwitch(x: Char) =
        match x:
        case "a": "got a"
        case "b": "got b"
        case _: "got some letter"

    def byteSwitch(x: Byte) =
        match x:
        case 97: "got a"  # "a"
        case 98: "got b"  # "b"
        case _: "got some letter"

    println(charSwitch("a"))
    println(byteSwitch(98))  # "b"
    println(charSwitch("z"))

    def implicitDefault(x: Int) =
        match x:
        case 0: 0

    try: implicitDefault(100000)
    except MatchError as e: println(e)
