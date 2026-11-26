def for1 = [(b, c) for a = 1 for b in List(a, 2) for c in List(3, 4)]
def for2 = [(a, b, c) for a = 1 for b = 2 for c in List(3, 4)]
def for3 = [(b, d) for a = 1 for b in List(a, 2) for c = 3 for d in List(c, 4)]
def for4 = [(b, c) for a = 1 for b in List(a, 2) if b > 1 for c in List(3, 4)]
def for5 = [(b, d) for a = 1 for b in List(a, 2) for c = 3 if b > 1 for d in List(c, 4)]
def for6 = [c for a = 1 for b = 2 for c in [(x, y) for x in List(a, b) for y = x * 2]]
def for7 = [a for a in List(1, 2, 3)]
def for8 = [(a, b, c) for a in List(1, 2) for b = a + 1 if b > 2 for c = b * 2 if c < 8]
def for9 = [a + b for a in List(1, 2) for b = a * 2 if b > 2]
def for10 = [a + b for a in List(1, 2) for b = a * 2]
def for11 = [a + b for a in List(1, 2) for b = a * 2 if b > 2 and b % 2 == 0]
def for12 = [a for a in List(1, 2) if a > 1]

object Test extends App:
    println(for1)
    println(for2)
    println(for3)
    println(for4)
    println(for5)
    println(for6)
    println(for7)
    println(for8)
    println(for9)
    println(for10)
    println(for11)
    println(for12)
