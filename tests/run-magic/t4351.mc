object Test:
    # was: StackOverflowError
    def main(args: Array[String]): Unit =
        try: (new BooleanPropImpl).value
        except RuntimeException as e: println("runtime exception")

trait Prop[@specialized(Boolean) +T]:
    def value: T

class PropImpl[+T] extends Prop[T]:
    def value: T = scala.sys.error("")

trait BooleanProp extends Prop[Boolean]
class BooleanPropImpl() extends PropImpl[Boolean], BooleanProp
