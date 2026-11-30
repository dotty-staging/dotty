from magic.language import adhocExtensions

class A extends C:
    override def f(x: Int) = x + 2
    override def closed() = ()    # needs adhocExtensions
