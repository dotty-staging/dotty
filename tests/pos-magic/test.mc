
def test =
  List(1, 2, 3).foldLeft:
    val z = 0
    z
  .apply: (x, y) =>
    x + y

