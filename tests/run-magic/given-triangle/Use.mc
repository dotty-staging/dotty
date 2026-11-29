from .language import `3.7`
witness val given_A: A = A()
witness val given_B: B = B()
witness val given_C: C = C()

def f(using a: A, b: B, c: C) =
    println(a.getClass)
    println(b.getClass)
    println(c.getClass)

@main def Test = f
