val x = Object()

enum Color:
    case Red
    case Green
enum E:
    uses x
    case A
    case B(y: Int)
