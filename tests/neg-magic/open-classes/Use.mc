class A extends Plain                    # error
class B extends Open                     # ok
class C(x: Int) extends Cas(x)           # error

def anon =
    new Plain:                           # error
        pass

# Classes in the same file need no `open`
class Base
class Derived extends Base               # ok
