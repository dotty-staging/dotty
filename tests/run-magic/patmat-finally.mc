object Test extends App:
    """ Test pattern matching and finally, see SI-5929."""
    def bar(s1: Object, s2: Object): Unit =
        match s1:
        case _: ()
        try: ()
        finally:
            match s2:
            case _: ()

    def x =
        match None:
        case _: ()
        try: 1
        finally: while (False): ()

    bar(None, None)
    x
