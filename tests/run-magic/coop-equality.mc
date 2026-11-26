object Test extends App:
    class ANY:
        def ===(that: ANY) = self `eq` that

    case class A(x: String) extends ANY:
        def ===(that: A) = self.x == that.x
        def ===(that: B) = self.x == that.x

    case class B(x: String) extends ANY:
        def ===(that: A) = self.x == that.x
        def ===(that: B) = self.x == that.x

    val a = A("")
    val b = B("")
    assert(a === b)
    assert(not ((a: ANY) === (b: ANY)))
