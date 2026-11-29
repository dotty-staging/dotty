#> using options -Werror -WunstableInlineAccessors

from scala.annotation import publicInBinary

object foo:
    trait Bar:
        inline def baz = Baz

    @publicInBinary private[foo] object Baz

@main def Test: Unit =
    bar =
        new foo.Bar:
            pass

    bar.baz
