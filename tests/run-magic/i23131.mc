from scala import NamedTuple

@main def Test =
    match Some((name = "Bob")):
    case Some(name = a): println(a)
