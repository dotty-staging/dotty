from scala.compiletime import erasedValue

class MyRegex[Pattern <: String & Singleton #[Literal constant]#]:
    inline def unapplySeq(s: CharSequence): Option[List[String]] =
        inline match erasedValue[Pattern]:
        case "foo": if s == "foo": Some(Nil) else: `None`
        case _: valueOf[Pattern].r.unapplySeq(s)

@main def Test: Unit =
    myRegexp1 = new MyRegex[{"foo"}]
    myRegexp2 = new MyRegex[{"f(o+)"}]
    match "foo":
    case myRegexp1(): ()  # Match ok
    case myRegexp2(x): ???
    match "foooo":
    case myRegexp1(): ???
    case myRegexp2(x): assert(x == "oooo")
