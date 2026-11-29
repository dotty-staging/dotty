# scalajs: --skip
# (getInterfaces() reflection is not supported in ScalaJS)

#> using options -language:experimental.specializedTraits

class Mammal extends Animal
class Binturong extends Mammal
class B extends A[Binturong]

@main def Test =
    traits = classOf[B].getInterfaces()
    assert(traits.exists(cl => cl.getName() == "A$$sp$Animal"))
