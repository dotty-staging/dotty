trait Encoder[T]

object Encoder:
    def derived[T](using scala.deriving.Mirror.Of[T]): Encoder[T] =
        new Encoder[T]:
            pass

case object Bar

enum Bar:
    derive Encoder
    case A, B

@main def Test: Unit = summon[Encoder[Bar]]
