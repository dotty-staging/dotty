# scalajs: --skip

class Outer:
    class Inner

@main def Test =
    assert(classOf[(_: Outer).Inner].getConstructors.head.getParameters.head.isSynthetic)
    assert:
        classOf[(_: Outer).Inner].getDeclaredFields.filter(_.getName == "$outer").exists(_.isSynthetic)
