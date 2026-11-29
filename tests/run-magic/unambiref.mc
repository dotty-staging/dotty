class A(val x: Int):
    class B extends A(2):
        println(self.x)

@main def Test =
    a = A(1)
    a.B()
