object Test:
    def main(args: Array[String]): Unit =
        println("CaseNums")
        test(CaseNums)
        println()
        println("IntNums")
        test(IntNums)

    def test(numbers: Numbers) =
        from .numbers import *
        val zero: Nat = Zero()
        val one: Nat = Succ(zero)
        val two: Nat = Succ(one)
        val three: Nat = Succ(two)
        match zero:
        case Succ(p): println("error")
        case Zero(_): println("ok")  # extra argument removed by language extension
        match one:
        case Zero(_): println("error")  # extra argument removed by language extension
        case Succ(p): println("ok")
        match zero:
        case (s: Succ): println("ok - unchecked error")
        case (z: Zero): println("ok - unchecked no error")

        def divOpt(a: Nat, b: Nat): Option[(Nat, Nat)] =
            match b:
            case Succ(p) as s: Some(safeDiv(a, s.asInstanceOf[Succ]))  # cast should not be needed with extension
            case _: `None`

        println(divOpt(one, zero))
        println(divOpt(three, two))

        def divOptExpanded(a: Nat, b: Nat): Option[(Nat, Nat)] =
            x0 = Succ.unapply(b)
            if (not x0.isEmpty):
                s = x0.refined
                p = x0.get
                Some(safeDiv(a, s))
            else: `None`

        println(divOptExpanded(one, zero))
        println(divOptExpanded(three, two))

trait Numbers:
    type Nat
    type Zero <: Nat
    type Succ <: Nat
    val Zero: ZeroExtractor

    trait ZeroExtractor:
        def apply(): Zero
        def unapply(nat: Nat): ZeroOpt  # check that ZeroOpt#Refined <: Nat

    trait ZeroOpt:
        type Refined = Zero  # optionally added by language extension
        def get: Null  # Language extension should remove this
        def isEmpty: Boolean

    val Succ: SuccExtractor

    trait SuccExtractor:
        def apply(nat: Nat): Succ
        def unapply(nat: Nat): {_: SuccOpt with type Refined <: {nat}}  # type could be inserted by the compiler if Refined is declared

    trait SuccOpt:
        type Refined <: Singleton
        def refined: Refined & Succ  # optionally added by language extension
        def get: Nat
        def isEmpty: Boolean

    #[implicit]# def SuccDeco(succ: Succ): SuccAPI

    trait SuccAPI:
        def pred: Nat

    def safeDiv(a: Nat, b: Succ): (Nat, Nat)

object CaseNums extends Numbers:
    trait NatClass

    case object ZeroObj extends NatClass, ZeroOpt:
        def get: Null = None  # Should be removed by language extension
        def isEmpty: Boolean = False
        type Refined = {self}
        def refined = self

    case class SuccClass(pred: NatClass) extends NatClass, SuccOpt:
        def get: NatClass = pred
        def isEmpty: Boolean = False
        type Refined = {self}
        def refined = self

    class EmptyZeroOpt extends ZeroOpt:
        def isEmpty: Boolean = True
        def get: Null = raise new Exception("empty")

    class EmptySuccOpt extends SuccOpt:
        def isEmpty: Boolean = True
        def get: NatClass = raise new Exception("empty")
        type Refined = Nothing
        def refined = raise new Exception("empty")

    type Nat = NatClass
    type Zero = {ZeroObj}
    type Succ = SuccClass

    object Zero extends ZeroExtractor:
        def apply(): Zero = ZeroObj
        def unapply(nat: Nat): ZeroOpt = if (nat == ZeroObj): ZeroObj else: new EmptyZeroOpt

    object Succ extends SuccExtractor:
        def apply(nat: Nat): Succ = SuccClass(nat)

        def unapply(nat: Nat) =
            match nat:
            case (succ: SuccClass): succ.asInstanceOf[{nat} & SuccClass]  # cast needed? looks like the type of succ was widden
            case _: new EmptySuccOpt

    def SuccDeco(succ: Succ): SuccAPI =
        new SuccAPI:
            def pred: Nat = succ.pred

    def safeDiv(a: Nat, b: Succ): (Nat, Nat) =
        def sdiv(div: Nat, rem: Nat): (Nat, Nat) =
            if (lessOrEq(rem, b)): (div, rem) else: sdiv(Succ(div), minus(rem, b))

        sdiv(Zero(), a)

    private def lessOrEq(a: Nat, b: Nat): Boolean =
        match (a, b):
        case (Succ(a1), Succ(b1)): lessOrEq(a1, b1)
        case (Zero(_), _): True  # extra argument removed by language extension
        case _: False

    # assumes a >= b
    private def minus(a: Nat, b: Nat): Nat =
        match (a, b):
        case (Succ(a1), Succ(b1)): minus(a1, b1)
        case _: a

object IntNums extends Numbers:
    type Nat = Int
    type Zero = Int  # 0
    type Succ = Int  # n > 0

    object Zero extends ZeroExtractor:
        def apply(): Int = 0

        def unapply(nat: Nat): ZeroOpt =
            new ZeroOpt:
                def isEmpty: Boolean = nat != 0
                def get: Null = None  # language extension will remove this

    object Succ extends SuccExtractor:
        def apply(nat: Nat): Int = nat + 1

        def unapply(nat: Nat) =
            new SuccOpt:
                def isEmpty: Boolean = nat <= 0
                def get: Int = nat - 1
                type Refined = {nat}
                def refined = nat

    def SuccDeco(succ: Succ): SuccAPI =
        new SuccAPI:
            def pred: Int = succ - 1

    def safeDiv(a: Nat, b: Succ): (Nat, Nat) = (a / b, a % b)
