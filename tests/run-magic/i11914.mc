class Wrapper[E <: Throwable]:
    object syntax:
        extension [A <: Matchable](a: E | A):
            transparent inline def foreach(f: A => Any): Unit =
                match a:
                case (e: E): ()
                case (a: A): f(a)

    def _catch[A](a: => A): E | A =
        try: a
        except E as e: e

object throwables extends Wrapper[Throwable]
from .throwables.syntax import *
@main def Test(): Unit = for x in throwables._catch(1 / 1): println(x)
