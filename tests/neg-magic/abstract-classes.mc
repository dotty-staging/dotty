abstract class A(x: Int):
    def f: Int
    def g = x

class B extends A(1):
    def f = 2

class C extends A(1)  # error

abstract case class AC(x: Int):
    def h: Int

class D extends AC(1)  # error
