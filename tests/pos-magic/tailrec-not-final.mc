# Magic has no `final`. A `@tailrec` method that is neither `open` nor abstract
# can only be overridden in its own file, so it qualifies if no class there does.
from scala.annotation import tailrec

class A:
    @tailrec def count(n: Int, acc: Int): Int =
        if n == 0: acc else: count(n - 1, acc + 1)

class B extends A:
    @tailrec def down(n: Int): Int =
        if n == 0: 0 else: down(n - 1)
