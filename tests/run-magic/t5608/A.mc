class A(val u: Long) extends AnyVal:
    def +(other: A) = new A(other.u + u)
