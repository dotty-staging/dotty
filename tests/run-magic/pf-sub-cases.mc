from scala.language.experimental import subCases

val pf: PartialFunction[Option[Option[Int]], String] =
    case Some(x2) if match x2:
        case Some(x3) if match x3:
            case 1: "a"
            case 2: "b"
    case Some(`None`): "c"

@main def Test =
    assert(pf(Some(Some(2))) == "b")
    assert(pf(Some(`None`)) == "c")
    assert(not pf.isDefinedAt(`None`))
    assert(not pf.isDefinedAt(Some(Some(3))))
