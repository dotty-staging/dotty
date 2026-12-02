def isVowel(ch: Char): Boolean = match ch:
    case c'a' | c'e' | c'i' | c'o' | c'u': True
    case _: False

def describe(x: Any): String = match x:
    case c"x": "the character x"
    case "x": "the string x"
    case _: "something else"

def kind(ch: Char): String = match ch:
    case c'\n': "newline"
    case c'\'': "quote"
    case c'{{': "brace"
    case _: s"other {ch}"

@main def Test =
    println(c'a')
    println(c"b".getClass.getName == "char")
    println(c'a'.toInt)
    println((c'a' + 1).toChar)
    println(c'A')
    println("a,b,c".split(c',').toList)
    println("banana".count(_ == c'a'))
    println("hello".filter(isVowel))
    println(describe(c'x'))
    println(describe("x"))
    println(describe('x'))
    println(List(c'\n', c"'", c'{{', c'z').map(kind))
    println(StringContext("q").c())
