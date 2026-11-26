object MyTypes:
    enum MyEnum:
        case Foo
        case Bar

object MyApi:
    from MyTypes export *

object MyUse:
    from .MyApi.MyEnum import Foo
    def foo = Foo

@main def Test = assert(MyUse.foo.toString == "Foo")
