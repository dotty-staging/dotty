# Methods whose body is an indented block after ':', with an inferred result type

class Ctx:
    def log(x: Int) = ()

trait C[T](elem: T):

    def plain(x: Int):
        val y = x + 1
        y * 2

    def no_params:
        elem

    def poly[U](f: T => U):
        val u = f(elem)
        u

    def with_using(x: Int)(using ctx: Ctx):
        ctx.log(x)
        x

    def with_doc(x: Int):
        """A leading docstring"""
        x + 1

    def trailing_doc(x: Int):
        x + 1
    """A trailing docstring"""

    def with_match(x: Int):
        match x:
        case 0: "zero"
        case _: "other"

    def with_end(x: Int):
        val y = x
        y
    end with_end

    def nested(x: Int):
        def inner(y: Int):
            x + y
        def other(y: Int): Int = x - y
        inner(other(1))

    # Mixed with the other forms of definitions and declarations
    def explicit(x: Int): Int = x
    def inferred(x: Int) = x
    def decl(x: Int): Int

extension (x: Int):
    def twice:
        x * 2
    def thrice = x * 3

def top_level(xs: List[Int]):
    for x in xs:
        println(x)
