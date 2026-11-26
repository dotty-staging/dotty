class CSuper:
    object A

class C extends CSuper:
    def f =
        match (A: AnyRef):
        case (_: {A}): "joepie"

object Test extends C, App:
    println(f)
