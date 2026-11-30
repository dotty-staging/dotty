class A extends C:
    override def f(x: Int) = x + 2  # ok
    override def closed() = ()    # error


