# Character literals `c'x'` and `c"x"` are constants of type Char

val a: Char = c'a'
val b = c"b"
val nl = c'\n'
val tab = c"\t"
val quote = c'\''
val dquote = c"\""
val quote2 = c"'"
val dquote2 = c'"'
val backslash = c'\\'
val unicode = c'A'
val brace = c'{{'
val lambda = c'λ'

inline val A = c'A' # an inline val requires a constant

def firstIsX(s: String): Boolean = s(0) == c'x'
def code: Int = c'a'.toInt
def next: Char = (c'a' + 1).toChar
def count(s: String): Int = s.count(_ == c',')
def chars: List[Char] = List(c'x', c'y', c'z')

def isVowel(ch: Char): Boolean = match ch:
    case c'a' | c'e' | c'i' | c'o' | c'u': True
    case _: False

def describe(x: Any): String = match x:
    case c"x": "the character x"
    case "x": "the string x"
    case _: "something else"

# A `c` interpolator other than the one of package `magic` is not a character literal
object Custom:
    extension (sc: StringContext):
        def c(args: *Any): String = sc.s(*args) + "!"
    def custom: String = c'ab{1 + 1}'
