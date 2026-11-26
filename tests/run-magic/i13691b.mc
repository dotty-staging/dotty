# https://github.com/scala/scala3/issues/13691
from .language.experimental import saferExceptions

trait Decoder[+T]:
    def apply(): T

witness val given_Decoder_throws: Decoder[Int `throws` Exception] =
    new Decoder[Int `throws` Exception]:
        def apply(): Int `throws` Exception = 1

@main def Test(): Unit =
    from .unsafeExceptions import canThrowAny
    summon[Decoder[Int `throws` Exception]]()
