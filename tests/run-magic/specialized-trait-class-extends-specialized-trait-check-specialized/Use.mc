# scalajs: --skip
# (getInterfaces() reflection is not supported in ScalaJS)

#> using options -language:experimental.specializedTraits
class Bar extends Foo[Int](10):
    def myMethod = "Hello I am a method"

class Bar2 extends Foo(10):
    def myMethod = "Hello I am a method"

@main def Test =
    y =
        new Foo(10):
            pass

    x = Bar()
    traits = classOf[Bar].getInterfaces()
    assert(traits.exists(cl => cl.getName() == "Foo$$sp$scala$Int"))
    traits2 = classOf[Bar2].getInterfaces()
    assert(traits2.exists(cl => cl.getName() == "Foo$$sp$scala$Int"))
