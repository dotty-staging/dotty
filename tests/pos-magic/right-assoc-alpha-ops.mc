class C:
  def `m1_:`(x: C): C = x
  def `m2`(x: C): C = x
  def `+:`(x: C): C = x

def test(a: C, b: C, c: C) =
  val x1 = a `m1_:` c
  val x2 = a `m1_:` b `m1_:` c
  val x3 = a `m2` b `m2` c
  val x4 = a +: b +: c
