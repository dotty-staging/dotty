# scalajs: --skip --pending

from scala.language import dynamics

object dynamicObject extends Dynamic:
    def applyDynamic(m: String)() = println("obj: " + m)
    self.foo()

class dynamicClass extends Dynamic:
    def applyDynamic(m: String)() = println("cls: " + m)
    self.bar()
    dynamicObject.bar()

abstract class dynamicAbstractClass extends Dynamic:
    def applyDynamic(m: String)(args: *Any): Unit
    self.pili(1, new dynamicClass, "hello")

trait dynamicTrait extends Dynamic:
    def applyDynamic(m: String)(args: *Any) = println("trait: " + m)
    def two = 2
    self.mili(1, 2, 3)
    two

object dynamicMixin extends dynamicAbstractClass, dynamicTrait:
    self.foo(`None`)

object Test:
    def main(args: Array[String]) =
        cls = new dynamicClass
        dynamicMixin
