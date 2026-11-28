class A:
    def greeting(name: String = "you") = s"Hello {name}"

class A2:
    inline def greeting(name: String = "you") = s"Hello {name}"

class B:
    val a = A()
    from a export *

class C:
    val a = A2()
    from a export greeting

@main def Test =
    b = B()
    println(b.a.greeting())  # works
    println(b.greeting("John"))  # works
    println(b.greeting())  # nope !
    c = C()
    println(c.a.greeting())  # works
    println(c.greeting("John"))  # works
    println(c.greeting())  # nope !
    w = Wolf()
    from .w import witness *
    println(summon[String])  # error: I found: w.bark(/* missing */summon[String])

class Dog:
    witness def bark(using msg: String = "Woof!"): String = s"bark: {msg}"

class Wolf:
    private val dog = Dog()
    from dog export witness *  # needs to be `export dog.{given, *}` to export the default arguments
