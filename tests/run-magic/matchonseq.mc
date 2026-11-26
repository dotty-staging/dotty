object Test extends App:
    match Vector(1, 2, 3):
    case head +: tail: println("It worked! head=" + head)
    match Vector(1, 2, 3):
    case init :+ last: println("It worked! last=" + last)
