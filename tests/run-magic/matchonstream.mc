# Disabled until https://github.com/scala/bug/issues/11687 gets fixed.
object Test extends App:
    match LazyList.`from`(1):
    case LazyList(1, 2, *x): println("It worked!")
