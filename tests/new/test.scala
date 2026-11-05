type T = (x: => Int) => Int
type U = (=> Int) => Int
val f = (x: => Int) => x
val g: U = x => x + 1