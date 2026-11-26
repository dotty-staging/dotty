from scala.annotation import switch

object Test extends App:
    def noSwitch(ch: Char, eof: Boolean) =
        match ch:
        case "a" if eof: println("a with oef")  # then branch

    def onlyThen(ch: Char, eof: Boolean) =
        match ch:
        case "a" if eof: println("a with oef")  # then branch
        case "c": ()

    def ifThenElse(ch: Char, eof: Boolean) =
        match ch:
        case "a" if eof: println("a with oef")  # then branch
        case "a" if eof: println("a with oef2")  # unreachable, but the analysis is not that sophisticated
        case "a": println("a")  # else-branch
        case "c": ()

    def defaultUnguarded(ch: Char, eof: Boolean) =
        match ch:
        case " " if eof: println("spacey oef")
        case _: println("default")

    def defaults(ch: Char, eof: Boolean) =
        match ch:
        case _ if eof: println("def with oef")  # then branch
        case _ if eof: println("def with oef2")  # unreachable, but the analysis is not that sophisticated
        case _: println("def")  # else-branch

    # test binders in collapsed cases (no need to run, it's "enough" to know it doesn't crash the compiler)
    def guard(x: Any): Boolean = True

    def testBinders =  # work around SI-6015
        try: println("")
        except Throwable as _ex_ :
            match _ex_ :
            case _ if guard(None): ()
            case x if guard(x): raise x
            case _: raise

    # def unreachable(ch: Char) = (ch: @switch) match {
    #   case 'a' => println("b") // ok
    #   case 'a' => println("b") // unreachable
    #   case 'c' =>
    # }

    noSwitch("a", True)
    onlyThen("a", True)  # 'a with oef'
    ifThenElse("a", True)  # 'a with oef'
    ifThenElse("a", False)  # 'a'
    defaults("a", True)  # 'def with oef'
    defaults("a", False)  # 'def'
    # test that it jumps to default case, no match error
    defaultUnguarded(" ", False)  # default
