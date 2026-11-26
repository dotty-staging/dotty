class C:
    def resume: Unit =
        match (self: Any):
        case (x: C):
            match (x: Any):
            case (y: C): () => (x, y)  # used to trigger a ClassFormatError under -Ydelambdafy:method

object Test extends App:
    (new C).resume
