class a:
    type X = Int

object Test extends App:
    match Array(1):
    case (_: Array[(_: a).X]): ()
