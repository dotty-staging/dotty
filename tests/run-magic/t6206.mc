class Outer:
    def apply(position: Inner): Unit = ()
    class Inner
    self.apply(new Inner)
    self(new Inner)  # error,

class Outer1:
    private val _self_ : {self} = self
    def apply(position: Inner): String = "outer"

    class Inner():
        def apply(arg: Inner): String = "inner"
        def testMe = List(_self_.apply(self), #[ a) this works ]# _self_(self), #[ b) this does not work! ]# self `apply` self, self(self)) `foreach` println

object Test:
    def main(args: Array[String]): Unit =
        o = new Outer1
        i = new o.Inner
        i.testMe
