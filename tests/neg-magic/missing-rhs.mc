#> using options -Ystop-after:parser

trait T:
    val x # error
    val (a, b) # error
    var y = 1 # error
    def f # error
    def g(y: Int) # error
    val ok1: Int
    var ok2: Int
    def ok3: Int
    def ok4 = 1
enum E # error
enum F extends T # error
