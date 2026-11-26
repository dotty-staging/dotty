trait T:
    override def clone(): String = "hi"

trait U extends T

class C1 extends U, Cloneable:
    def f1 = (self: T).clone()
    def f2 = (self: U).clone()
    def f3 = (self: C1).clone()

class C2:
    def f1(t: T) = t.clone()
    def f2(t: U) = t.clone()
    def f3(t: C1) = t.clone()

object Test:
    def main(arg: Array[String]): Unit =
        r = new StringBuffer
        c1 = new C1
        r.append(c1.f1)
        r.append(c1.f2)
        r.append(c1.f3)

        t =
            new T:
                pass

        u =
            new U:
                pass

        c2 = new C2
        r.append(c2.f1(t))
        r.append(c2.f1(u))
        r.append(c2.f1(c1))
        r.append(c2.f2(u))
        r.append(c2.f2(c1))
        r.append(c2.f3(c1))
        r.toString
