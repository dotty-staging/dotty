object foo:
    from .annotation import static
    class MirrorHelpers

    object MirrorHelpers:
        @static def throwStuff(i: Int): Any = raise new NoSuchElementException(String.valueOf(i))

@main def Test =
    try:
        foo.MirrorHelpers.throwStuff(23)
        ???  # ko
    except Throwable as _ex_ :
        match _ex_ :
        case (ex: NoSuchElementException) if ex.getMessage == "23": ()
        case _: raise  # ok
