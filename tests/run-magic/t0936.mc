object Test extends App:
    def foo =
        trait MouseEventType:
            def x: String

        case object Clicked extends MouseEventType:
            def x = "Clicked"

        trait MouseHandler:
            def mouseClicked() = handleEvent(Clicked)
            def handleEvent(t: MouseEventType) = t.x

        new MouseHandler:
            pass
        .handleEvent(Clicked)

    assert(foo == "Clicked")
