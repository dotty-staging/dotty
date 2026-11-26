# scalajs: --skip

#############################################################################
# Programmation IV - 2002 - Week 07
#############################################################################

object M0:
    trait Expr:
        def isNumber: Boolean
        def isSum: Boolean
        def numValue: Int
        def leftOp: Expr
        def rightOp: Expr

    class Number(n: Int) extends Expr:
        def isNumber: Boolean = True
        def isSum: Boolean = False
        def numValue: Int = n
        def leftOp: Expr = sys.error("Number.leftOp")
        def rightOp: Expr = sys.error("Number.rightOp")

    class Sum(e1: Expr, e2: Expr) extends Expr:
        def isNumber: Boolean = False
        def isSum: Boolean = True
        def numValue: Int = sys.error("Sum.numValue")
        def leftOp: Expr = e1
        def rightOp: Expr = e2

    class Prod(e1: Expr, e2: Expr) extends Expr:
        def isNumber: Boolean = False
        def isSum: Boolean = False
        def numValue: Int = sys.error("Prod.numValue")
        def leftOp: Expr = e1
        def rightOp: Expr = e2

    class Var(x: String) extends Expr:
        def isNumber: Boolean = False
        def isSum: Boolean = False
        def numValue: Int = sys.error("Var.numValue")
        def leftOp: Expr = sys.error("Var.leftOp")
        def rightOp: Expr = sys.error("Var.rightOp")

    def eval(e: Expr): Int =
        if (e.isNumber): e.numValue
        else if (e.isSum): eval(e.leftOp) + eval(e.rightOp)
        else: sys.error("unknown expression")

    def test =
        Console.println("        0 = " + eval(new Number(0)))
        Console.println("        1 = " + eval(new Number(1)))
        Console.println("    0 + 1 = " + eval(new Sum(new Number(0), new Number(1))))
        Console.println("    1 + 2 = " + eval(new Sum(new Number(1), new Number(2))))
        Console.println:
            "2 + 3 + 4 = " + eval(new Sum(new Sum(new Number(2), new Number(3)), new Number(4)))
        Console.println()

#############################################################################

object M1:
    trait Expr:
        def eval: Int

    class Number(n: Int) extends Expr:
        def eval: Int = n

    class Sum(e1: Expr, e2: Expr) extends Expr:
        def eval: Int = e1.eval + e2.eval

    def test =
        Console.println("        0 = " + new Number(0).eval)
        Console.println("        1 = " + new Number(1).eval)
        Console.println("    0 + 1 = " + new Sum(new Number(0), new Number(1)).eval)
        Console.println("    1 + 2 = " + new Sum(new Number(1), new Number(2)).eval)
        Console.println("2 + 3 + 4 = " + new Sum(new Sum(new Number(2), new Number(3)), new Number(4)).eval)
        Console.println()

#############################################################################

object M2:
    trait Expr
    case class Number(n: Int) extends Expr
    case class Sum(e1: Expr, e2: Expr) extends Expr

    def eval(e: Expr): Int =
        match e:
        case Number(n): n
        case Sum(e1, e2): eval(e1) + eval(e2)

    def test =
        Console.println("        0 = " + eval(Number(0)))
        Console.println("        1 = " + eval(Number(1)))
        Console.println("    0 + 1 = " + eval(Sum(Number(0), Number(1))))
        Console.println("    1 + 2 = " + eval(Sum(Number(1), Number(2))))
        Console.println("2 + 3 + 4 = " + eval(Sum(Sum(Number(2), Number(3)), Number(4))))
        Console.println()

#############################################################################

object M3:
    trait Expr:
        def eval: Int =
            match self:
            case Number(n): n
            case Sum(e1, e2): e1.eval + e2.eval

    case class Number(n: Int) extends Expr
    case class Sum(e1: Expr, e2: Expr) extends Expr

    def test =
        Console.println("        0 = " + Number(0).eval)
        Console.println("        1 = " + Number(1).eval)
        Console.println("    0 + 1 = " + Sum(Number(0), Number(1)).eval)
        Console.println("    1 + 2 = " + Sum(Number(1), Number(2)).eval)
        Console.println("2 + 3 + 4 = " + Sum(Sum(Number(2), Number(3)), Number(4)).eval)
        Console.println()

#############################################################################

object M4:
    def concat[a](xss: List[List[a]]): List[a] =
        match xss:
        case List(): List()
        case xs :: xss1: xs ::: concat(xss1)

    def test_concat[a](xss: List[List[a]]) =  # !!! .toString
        Console.println(concat(xss).toString + " = concat(" + xss + ")")

    def test =
        test_concat(List())
        test_concat(List(List()))
        test_concat(List(List(), List()))
        test_concat(List(List(), List(), List()))
        test_concat(List(List(1, 2, 3, 4, 5, 6)))
        test_concat(List(List(1, 2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_concat(List(List(1, 2, 3), List(4, 5, 6)))
        test_concat(List(List[Int](), List(1, 2, 3, 4, 5, 6)))  # !!! [int]
        test_concat(List(List(1, 2, 3, 4, 5, 6), List[Int](), List[Int]()))  # !!! [int]
        test_concat(List(List(1, 2, 3, 4, 5), List(6), List[Int]()))  # !!! [int]
        test_concat(List(List(1, 2, 3), List(4, 5, 6), List[Int]()))  # !!! [int]
        test_concat(List(List(1), List(2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_concat(List(List[Int](), List(1, 2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_concat(List(List[Int](), List(1, 2, 3, 4, 5), List(6)))  # !!! [int]
        test_concat(List(List[Int](), List(1, 2, 3), List(4, 5, 6)))  # !!! [int]
        test_concat(List(List[Int](), List(1), List(2, 3, 4, 5, 6)))  # !!! [int]
        test_concat(List(List[Int](), List[Int](), List(1, 2, 3, 4, 5, 6)))  # !!! [int]
        test_concat(List(List(1, 2), List(3, 4), List(5, 6)))
        Console.println()

#############################################################################

object M5:
    def zipFun[a, b](xs: List[a], ys: List[b]): List[Tuple2[a, b]] =
        match (xs, ys):
        case (List(), _): List()
        case (_, List()): List()
        case (x :: xs1, y :: ys1): (x, y) :: zipFun(xs1, ys1)

    def test_zipFun[a, b](xs: List[a], ys: List[b]) =  # !!! .toString
        Console.println(zipFun(xs, ys).toString + " = zipFun(" + xs + "," + ys + ")")

    def test =
        test_zipFun(List(), List())
        test_zipFun(List(), List("a", "b", "c"))
        test_zipFun(List(1, 2, 3), List())
        test_zipFun(List(1), List("a"))
        test_zipFun(List(1), List("a", "b", "c"))
        test_zipFun(List(1, 2, 3), List("a"))
        test_zipFun(List(1, 2), List("a", "b"))
        test_zipFun(List(1, 2), List("a", "b", "c"))
        test_zipFun(List(1, 2, 3), List("a", "b"))
        test_zipFun(List(1, 2, 3), List("a", "b", "c"))
        Console.println()

#############################################################################

object M6:
    def zipFun[a, b](xs: List[a], ys: List[b]): List[Tuple2[a, b]] =
        match ((xs, ys): @unchecked):
        # !!! case (List(), _), (_, List()) => List()
        case (x :: xs1, y :: ys1): (x, y) :: zipFun(xs1, ys1)

    def test_zipFun[a, b](xs: List[a], ys: List[b]) =  # !!! .toString
        Console.println(zipFun(xs, ys).toString + " = zipFun(" + xs + "," + ys + ")")

    def test =
        test_zipFun(List(), List())
        test_zipFun(List(), List("a", "b", "c"))
        test_zipFun(List(1, 2, 3), List())
        test_zipFun(List(1), List("a"))
        test_zipFun(List(1), List("a", "b", "c"))
        test_zipFun(List(1, 2, 3), List("a"))
        test_zipFun(List(1, 2), List("a", "b"))
        test_zipFun(List(1, 2), List("a", "b", "c"))
        test_zipFun(List(1, 2, 3), List("a", "b"))
        test_zipFun(List(1, 2, 3), List("a", "b", "c"))
        Console.println()

#############################################################################

object M7:
    def heads[a](xss: List[List[a]]): List[a] =
        xss.flatMap:
            case x :: xs: List(x)
            case List(): List()

    def test_heads[a](xss: List[List[a]]) =  # !!! .toString
        Console.println(heads(xss).toString + " = heads(" + xss + ")")

    def test =
        test_heads(List())
        test_heads(List(List()))
        test_heads(List(List(), List()))
        test_heads(List(List(), List(), List()))
        test_heads(List(List(1, 2, 3, 4, 5, 6)))
        test_heads(List(List(1, 2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3, 4, 5, 6)))  # !!! [int]
        test_heads(List(List(1, 2, 3, 4, 5, 6), List[Int](), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List[Int](), List(1, 2, 3, 4, 5, 6)))  # !!! [int]
        test_heads(List(List(1), List(2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1), List(2, 3, 4, 5, 6)))  # !!! [int]
        test_heads(List(List(1, 2, 3), List(4, 5, 6)))
        test_heads(List(List(1, 2, 3), List(4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3), List(4, 5, 6)))  # !!! [int]
        test_heads(List(List(1, 2, 3, 4, 5), List(6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3, 4, 5), List(6)))  # !!! [int]
        test_heads(List(List(1, 2), List(3, 4), List(5, 6)))
        Console.println()

#############################################################################

object M8:
    def heads[a](xss: List[List[a]]): List[a] =
        xss.flatMap: y =>
            match y:
            case x :: xs: List(x)
            case List(): List()

    def test_heads[a](xss: List[List[a]]) =  # !!! .toString
        Console.println(heads(xss).toString + " = heads(" + xss + ")")

    def test =
        test_heads(List())
        test_heads(List(List()))
        test_heads(List(List(), List()))
        test_heads(List(List(), List(), List()))
        test_heads(List(List(1, 2, 3, 4, 5, 6)))
        test_heads(List(List(1, 2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3, 4, 5, 6)))  # !!! [int]
        test_heads(List(List(1, 2, 3, 4, 5, 6), List[Int](), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List[Int](), List(1, 2, 3, 4, 5, 6)))  # !!! [int]
        test_heads(List(List(1), List(2, 3, 4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1), List(2, 3, 4, 5, 6)))  # !!! [int]
        test_heads(List(List(1, 2, 3), List(4, 5, 6)))
        test_heads(List(List(1, 2, 3), List(4, 5, 6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3), List(4, 5, 6)))  # !!!
        test_heads(List(List(1, 2, 3, 4, 5), List(6), List[Int]()))  # !!! [int]
        test_heads(List(List[Int](), List(1, 2, 3, 4, 5), List(6)))  # !!! [int]
        test_heads(List(List(1, 2), List(3, 4), List(5, 6)))
        Console.println()

#############################################################################

object M9:
    trait Expr:
        def `derive`(v: Var): Expr =
            match self:
            case Number(_): Number(0)
            case Var(name): if (name == v.name): Number(1) else: Number(0)
            case Sum(e1, e2): Sum(e1 `derive` v, e2 `derive` v)
            case Prod(e1, e2): Sum(Prod(e1, e2 `derive` v), Prod(e2, e1 `derive` v))

    case class Number(x: Int) extends Expr:
        override def toString = "Number(" + x + ")"  # !!! remove !

    case class Var(name: String) extends Expr:
        override def toString = "Var(" + name + ")"  # !!! remove !

    case class Sum(e1: Expr, e2: Expr) extends Expr:
        override def toString = "Sum(" + e1 + ", " + e2 + ")"  # !!! remove !

    case class Prod(e1: Expr, e2: Expr) extends Expr:
        override def toString = "Prod(" + e1 + ", " + e2 + ")"  # !!! remove !

    def test =
        x = Var("x")
        f0 = Prod(x, x)
        f1 = f0 `derive` x
        Console.println("f (x) = " + f0)
        Console.println("f'{x} = " + f1)
        Console.println()

#############################################################################

object MA:
    def lookup[k, v](xs: List[Tuple2[k, v]], k: k): v =
        match xs:
        case List(): sys.error("no value for " + k)
        case (k1, v1) :: xs1: if (k1 == k): v1 else: lookup(xs1, k)

    trait Expr:
        def +(that: Expr) = Sum(self, that)
        def *(that: Expr) = Prod(self, that)

        def `derive`(v: Var): Expr =
            match self:
            case Number(_): Number(0)
            case Var(name): if (name == v.name): Number(1) else: Number(0)
            case Sum(e1, e2): (e1 `derive` v) + (e2 `derive` v)
            case Prod(e1, e2): e1 * (e2 `derive` v) + e2 * (e1 `derive` v)

    case class Number(x: Int) extends Expr:
        override def toString = x.toString

    case class Var(name: String) extends Expr:
        override def toString = name

    case class Sum(e1: Expr, e2: Expr) extends Expr:
        override def toString = e1.toString + " + " + e2.toString

    case class Prod(e1: Expr, e2: Expr) extends Expr:
        override def toString =
            def factorToString(e: Expr) =
                match e:
                case Sum(_, _): "(" + e.toString + ")"
                case _: e.toString

            factorToString(e1) + " * " + factorToString(e2)

    def eval(e: Expr): Int =
        match e:
        case Number(n): n
        case Var(_): sys.error("cannot evaluate variable")
        case Sum(e1, e2): eval(e1) + eval(e2)
        case Prod(e1, e2): eval(e1) * eval(e2)

    def evalvars(xs: List[(String, Int)]): Expr => Int =
        def loop(e: Expr): Int =
            match e:
            case Number(n): n
            case Var(name): lookup(xs, name)
            case Sum(e1, e2): loop(e1) + loop(e2)
            case Prod(e1, e2): loop(e1) * loop(e2)

        loop

    def test =
        x = Var("x")
        f0 = x * x
        f1 = f0 `derive` x
        Console.println("f (x) = " + f0)
        Console.println("f'{x} = " + f1)
        g0 = Number(2) * x * x + Number(3) * x
        g1 = g0 `derive` x
        Console.println("g (x) = " + g0)
        Console.println("g'{x} = " + g1)
        Console.println("g (3) = " + evalvars(List(("x", 3)))(g0))
        Console.println("g'{3} = " + evalvars(List(("x", 3)))(g1))
        Console.println()

#############################################################################

object Utils:
    private def power0(x: Int, y: Int): Int =
        if (y == 1): x
        else if (y % 2 == 0): power0(x * x, y / 2)
        else: x * power0(x, y - 1)

    def power(x: Int, y: Int): Int =
        match (x, y):
        case (0, 0): sys.error("power(0,0)")
        case (0, _): 0
        case (1, _): 1
        case (_, 0): 1
        case (_, 1): x
        case (_, 2): x * x
        case (_, _): if (y < 0): 1 / power0(x, y) else: power0(x, y)

    def lookup(entries: List[(String, Int)], key: String): Int =
        match entries:
        case List(): sys.error("no value for " + key)
        case (k, v) :: _ if (k == key): v
        case _ :: rest: lookup(rest, key)

    def compare(xs: List[String], ys: List[String]): Int =
        match (xs, ys):
        case (List(), List()): 0
        case (List(), _): -1
        case (_, List()): +1
        case (x :: xs, y :: ys):
            diff = x.compareTo(y)
            if (diff != 0): diff else: compare(xs, ys)

object MB:
    from .Utils import *

    trait Expr:
        private def count: Int =
            match self:
            case Lit(n): n
            case Mul(Lit(n), _): n
            case _: 1

        private def term: Expr =
            match self:
            case Lit(_): Lit(1)
            case Mul(Lit(_), r): r
            case _: self

        private def vars: List[String] =
            match self:
            case Var(n): List(n)
            case Mul(l, r): l.vars ::: r.vars
            case Pow(l, n):
                vs = l.vars
                List.range(0, n).flatMap(i => vs)
            case _: List()

        private def +<(that: Expr): Boolean = (self +<? that) < 0
        private def +<=(that: Expr): Boolean = (self +<? that) <= 0

        private def +<?(that: Expr): Int =
            match (self, that):
            case (Add(_, _), _): 0
            case (_, Add(_, _)): 0
            case (_, _): compare(self.vars, that.vars)

        def +(that: Expr): Expr =
            if (that +<= self):
                match (self, that):
                case (_, Lit(0)): self
                case (Lit(l), Lit(r)): Lit(l + r)
                case (_, Add(rl, rr)): (self + rl) + rr
                case (Add(ll, lr), _) if (lr +<= that): ll + (that + lr)
                case (_, _):
                    l = self.term
                    r = that.term
                    if (l `equ` r): Lit(self.count + that.count) * r else: Add(self, that)
            else: that + self

        private def *<(that: Expr): Boolean = (self *<? that) < 0
        private def *<=(that: Expr): Boolean = (self *<? that) <= 0

        private def *<?(that: Expr): Int =
            match (self, that):
            case (Mul(_, _), _): 0
            case (_, Mul(_, _)): 0
            case (Add(_, _), Add(_, _)): 0
            case (Add(_, _), _): -1
            case (_, Add(_, _)): +1
            case (Lit(_), Lit(_)): 0
            case (Lit(_), _): -1
            case (_, Lit(_)): +1
            case (Var(l), Var(r)): l.compareTo(r)
            case (Var(_), Pow(r, _)): if (self *<= r): -1 else: +1
            case (Pow(l, _), Var(_)): if (l *< that): -1 else: +1
            case (Pow(l, _), Pow(r, _)): l *<? r

        def *(that: Expr): Expr =
            if (self *<= that):
                match (self, that):
                case (Lit(0), _): self
                case (Lit(1), _): that
                case (Mul(ll, lr), r): ll * (lr * r)
                case (Add(ll, lr), r): ll * r + lr * r
                case (Lit(l), Lit(r)): Lit(l * r)
                case (Var(_), Var(_)) if (self `equ` that): Pow(self, 2)
                case (Var(_), Pow(r, n)) if (self `equ` r): Pow(self, n + 1)
                case (Pow(ll, lr), Pow(rl, rr)) if (ll `equ` rl): Pow(ll, lr + rr)
                case (l, Mul(rl, rr)) if (rl *<= l): (rl * l) * rr
                case (_, _): Mul(self, that)
            else: that * self

        def ^(that: Int): Expr =
            match (self, that):
            case (_, 1): self
            case (Lit(i), n): Lit(power(i, n))
            case (Var(_), n): Pow(self, n)
            case (Add(_, _), n): self * (self ^ (n - 1))
            case (Mul(l, r), n): (l ^ n) * (r ^ n)
            case (Pow(e, m), n): Pow(e, m + n)

        def `derive`(v: Var): Expr =
            match self:
            case Lit(_): Lit(0)
            case Var(name): if (name == v.name): Lit(1) else: Lit(0)
            case Add(e1, e2): (e1 `derive` v) + (e2 `derive` v)
            case Mul(e1, e2): e1 * (e2 `derive` v) + e2 * (e1 `derive` v)
            case Pow(e1, i2): Lit(i2) * (e1 `derive` v) * (e1 ^ (i2 - 1))

        def evaluate(vars: List[(String, Int)]): Int =
            match self:
            case Lit(cst): cst
            case Var(name): lookup(vars, name)
            case Add(l, r): l.evaluate(vars) + r.evaluate(vars)
            case Mul(l, r): l.evaluate(vars) * r.evaluate(vars)
            case Pow(l, r): power(l.evaluate(vars), r)

        def equ(that: Expr): Boolean =
            match (self, that):
            case (Lit(l), Lit(r)): l == r
            case (Var(l), Var(r)): l == r
            case (Add(ll, lr), Add(rl, rr)): (ll `equ` rl) and (lr `equ` rr)
            case (Mul(ll, lr), Mul(rl, rr)): (ll `equ` rl) and (lr `equ` rr)
            case (Pow(ll, lr), Pow(rl, rr)): (ll `equ` rl) and (lr == rr)
            case _: False

    case class Lit(x: Int) extends Expr:
        override def toString = x.toString

    case class Var(name: String) extends Expr:
        override def toString = name

    case class Add(e1: Expr, e2: Expr) extends Expr:
        override def toString = e1.toString + " + " + e2.toString  # !!! .toString

    case class Mul(e1: Expr, e2: Expr) extends Expr:
        override def toString =
            def factorToString(e: Expr) =
                match e:
                case Add(_, _): "(" + e.toString + ")"
                case _: e.toString

            factorToString(e1) + " * " + factorToString(e2)

    case class Pow(e1: Expr, i2: Int) extends Expr:
        override def toString =
            def factorToString(e: Expr) =
                match e:
                case Add(_, _): "(" + e.toString + ")"
                case Mul(_, _): "(" + e.toString + ")"
                case _: e.toString

            factorToString(e1) + "^" + i2

    def test =
        _1 = Lit(1)
        _2 = Lit(2)
        _3 = Lit(3)
        _4 = Lit(4)
        _5 = Lit(5)
        x = Var("x")
        ta = (_1 + (_2 + x))
        tb = (_1 + (x + _2))
        tc = ((_1 + x) + _2)
        td = ((x + _1) + _2)
        te = ((x + _1) + (x + _2))
        tf = ((_1 + x) + (_2 + x))
        tg = x + x + (x * _2) + x + x
        th = x * x * (x ^ 2) * x * x
        Console.println("ta(x) = " + ta)
        Console.println("tb(x) = " + tb)
        Console.println("tc(x) = " + tc)
        Console.println("td(x) = " + td)
        Console.println("te(x) = " + te)
        Console.println("tf(x) = " + tf)
        Console.println("tg(x) = " + tg)
        Console.println("th(x) = " + th)
        Console.println()
        f4 = (x + _3) * (_2 + x) * x * (x + _1) + (x + _5) * (x * (x + _2) + x + _1) + (x ^ 2) + x
        f3 = f4.`derive`(x)
        f2 = f3.`derive`(x)
        f1 = f2.`derive`(x)
        f0 = f1.`derive`(x)
        Console.println("f4(x) = " + f4)
        Console.println("f3(x) = " + f3)
        Console.println("f2(x) = " + f2)
        Console.println("f1(x) = " + f1)
        Console.println("f0(x) = " + f0)
        Console.println()

        def check(n: String, f: Expr, x: Int, e: Int): Unit =
            val a: Int = f.evaluate(List(("x", x)))
            val s: String = if (a == e): "ok" else: "KO(" + e + ")"
            Console.println(n + "(" + x + ") = " + a + " " + s)

        check("f4", f4, 0, 5)
        check("f4", f4, 1, 56)
        check("f4", f4, 2, 203)
        check("f4", f4, 3, 524)
        check("f4", f4, 4, 1121)
        Console.println()
        check("f3", f3, 0, 23)
        check("f3", f3, 1, 88)
        check("f3", f3, 2, 219)
        check("f3", f3, 3, 440)
        Console.println()
        check("f2", f2, 0, 40)
        check("f2", f2, 1, 94)
        check("f2", f2, 2, 172)
        Console.println()
        check("f1", f1, 0, 42)
        check("f1", f1, 1, 66)
        Console.println()
        check("f0", f0, 0, 24)
        Console.println()

#############################################################################

object Test:
    def main(args: Array[String]): Unit =
        M0.test
        M1.test
        M2.test
        M3.test
        M4.test
        M5.test
        # !!! M6.test;
        M7.test
        M8.test
        M9.test
        MA.test
        MB.test
        ()
#############################################################################
