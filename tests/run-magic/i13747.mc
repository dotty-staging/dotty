var res := ""

trait Bar:
    def +(that: Bar): Bar = new Plus(self, that)
    transparent inline def -(that: Bar): Bar = new Minus(self, that)

class LHS extends Bar:
    res += "LHS "

class RHS extends Bar:
    res += "RHS "

class Plus(lhs: Bar, rhs: Bar) extends Bar:
    res += "op"

class Minus(lhs: Bar, rhs: Bar) extends Bar:
    res += "op"

@main def Test =
    pls = new LHS + new RHS
    plsRes = res
    res := ""
    min = new LHS - new RHS
    assert(plsRes == res)
