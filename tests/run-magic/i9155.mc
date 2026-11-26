# scalajs: --skip

object Foo:
    @scala.annotation.targetName("w") def \/\/ = "W"

object Bar:
    from Foo export *

@main def Test =
    assert(Foo.getClass.getMethods.exists(_.getName == "w"))
    assert(Bar.getClass.getMethods.exists(_.getName == "w"))
