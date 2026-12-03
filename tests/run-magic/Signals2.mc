# An alternative to Signals1 that does not rely on an uninitialized variable
from .annotation.unchecked import *

object frp:
    trait Signal[+T]:
        def apply()(using caller: Signal.Caller): T

    object Signal:
        abstract class AbstractSignal[+T] extends Signal[T]:
            private var observers: Set[Caller] := Set()
            private var currentValue: T := eval(self)
            #[protected]# def eval(caller: Caller): T

            #[protected]# def computeValue(): Unit =
                newValue = eval(self)
                observeChange = observers.nonEmpty and newValue != currentValue
                currentValue := newValue
                if observeChange:
                    obs = observers
                    observers := Set()
                    obs.foreach(_.computeValue())

            def apply()(using caller: Caller): T =
                observers += caller
                assert(not caller.observers.contains(self), "cyclic signal definition")
                currentValue
        end AbstractSignal

        def apply[T](expr: Caller ?=> T): Signal[T] =
            new AbstractSignal[T]:
                #[protected]# def eval(caller: Caller) = expr(using caller)
                computeValue()

        class Var[T](private var expr: Caller ?=> T) extends AbstractSignal[T]:
            #[protected]# def eval(caller: Caller) = expr(using caller)

            def update(expr: Caller ?=> T): Unit =
                self.expr := expr
                computeValue()
        end Var

        opaque type Caller = AbstractSignal[?]

        witness val noCaller: Caller =
            new AbstractSignal[Unit]:
                #[protected]# def eval(caller: Caller) = ()
                override def computeValue() = ()
    end Signal
end frp

from .frp import *

class BankAccount:
    def balance: Signal[Int] = myBalance
    private val myBalance: Signal.Var[Int] = Signal.Var(0)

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
