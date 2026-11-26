from .annotation import targetName

object Test extends App:
    case class Rational(n: Int, d: Int):
        #[infix]# def +(that: Rational) = Rational(self.n * that.d + that.n * self.d, self.d * that.d)
        @targetName("multiply") #[infix]# def *(that: Rational) = Rational(self.n * that.n, self.d * that.d)

    val r1 = Rational(1, 2)
    val r2 = Rational(2, 3)
    println(r1 * r2)
    println(r1 + r2)
