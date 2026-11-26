# shouldn't result in a verify error when run...
object Test extends App:
    @annotation.tailrec def test(meh: Boolean): Boolean =
        match Some("a"):
        case x:
            match x:
            case Some(_): if (meh): test(False) else: False
            case _: test(False)

    println(test(True))
