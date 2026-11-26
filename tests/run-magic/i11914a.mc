object Wrapper:
    type E <: Throwable

    class C:
        object syntax:
            extension [A <: Matchable](a: E | A):
                transparent inline def foreach(f: A => Any): Unit =
                    match a:
                    case (e: E): self[Wrapper].n + m
                    case (a: A): f(a)

            val m: Int = 4

    def _catch[A](a: => A): E | A =
        try: a
        except E as e: e

    val n: Int = 3

object throwables extends Wrapper.C
from .throwables.syntax import *
@main def Test(): Unit = for x in Wrapper._catch(1 / 1): println(x)
