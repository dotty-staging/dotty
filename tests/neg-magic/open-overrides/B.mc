open class B extends C(1, 2):
    override def f(x: Int) = x + 3       # overrides are not open unless declared open
