from .annotation.unchecked import *
from .compiletime import uninitialized

object frp:
    sealed class Signal[+T](expr: Signal.Caller ?=> T):
        private var myExpr: Signal.Caller => T := uninitialized
        private var myValue: T := uninitialized
        private var observers: Set[Signal.Caller] := Set()
        changeTo(expr)

        #[protected]# def changeTo(expr: Signal.Caller ?=> T @uncheckedVariance): Unit =
            myExpr := (caller => expr(using caller))
            computeValue()

        def apply()(using caller: Signal.Caller) =
            observers += caller
            assert(not caller.observers.contains(self), "cyclic signal definition")
            myValue

        #[protected]# def computeValue(): Unit =
            newValue = myExpr(self)
            observeChange = observers.nonEmpty and newValue != myValue
            myValue := newValue
            if observeChange:
                obs = observers
                observers := Set()
                obs.foreach(_.computeValue())

    object Signal:
        type Caller = Signal[?]

        witness object noCaller extends Caller(???):
            override def computeValue() = ()
    end Signal

    class Var[T](expr: Signal.Caller ?=> T) extends Signal[T](expr):
        def update(expr: Signal.Caller ?=> T): Unit = changeTo(expr)
    end Var
end frp

from .frp import *

class BankAccount:
    def balance: Signal[Int] = myBalance
    private var myBalance: Var[Int] := Var(0)

    def deposit(amount: Int): Unit =
        if amount > 0:
            b = myBalance()
            myBalance() := b + amount

    def withdraw(amount: Int): Int =
        if 0 < amount and amount <= balance():
            b = myBalance()
            myBalance() := b - amount
            myBalance()
        else: raise new AssertionError("insufficient funds")
end BankAccount

@main def Test() =
    def consolidated(accts: List[BankAccount]): Signal[Int] = Signal(accts.map(_.balance()).sum)
    a = BankAccount()
    b = BankAccount()
    c = consolidated(List(a, b))
    println(c())
    a.deposit(10)
    println(c())
    b.deposit(20)
    println(c())
end Test
