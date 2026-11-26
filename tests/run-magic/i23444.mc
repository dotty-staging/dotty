from .annotation import *

class Path(action: () => Unit, parent: Option[Path]):
    object O:
        @tailrec def apply(): Unit =
            action()
            match parent:
            case Some(p): p.O.apply()
            case `None`: ()

@main def Test: Unit =
    var counter := 0

    fun =
        () =>
            counter += 1
            if counter > 2: raise AssertionError("bad loop")

    path = Path(fun, Some(Path(fun, `None`)))
    path.O()
