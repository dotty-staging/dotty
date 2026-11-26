#> using options -Werror
from .annotation import switch
from .util import Try

@main def Test =
    def species(name: String) =
        match (name.toLowerCase: @switch):
        case "fido": "dog"
        case "garfield" | "deuteronomy": "cat"
        case "wanda": "fish"
        case "henry": "horse"

    List("fido", "garfield", "wanda", "henry", "felix", "deuteronomy").foreach: n =>
        println(s"{n} {Try(species(n))}")
    println("=====")

    def collide(`in`: String) =
        match (`in`: @switch):
        case "AaAa": 1
        case "BBBB": 2
        case "cCCc": 3
        case x if x == "ddDd": 4

    List("AaAa", "BBBB", "BBAa", "cCCc", "ddDd", "EEee").foreach: s =>
        println(s"{s} {s.`##`} {Try(collide(s))}")
    println("=====")

    def unitary(`in`: String) =
        match (`in`: @switch):
        case "A": ()
        case x: raise new MatchError(x)

    List("A", "X").foreach(s => println(s"{s} {Try(unitary(s))}".replace("undefined", "()")))  # replace for portability on Scala.js
    println("=====")

    def nullFun(`in`: String) =
        match (`in`: @switch):
        case "1": 1
        case None: 2
        case "": 3

    List("", None, "7").foreach(s => println(s"{s} {Try(nullFun(s))}"))
    println("=====")

    def default(`in`: String) =
        match (`in`: @switch):
        case "pig": 1
        case _: 2

    List("pig", "dog").foreach(s => println(s"{s} {Try(default(s))}"))
    println("=====")

    def onceOnly(`in`: Iterator[String]) =
        match (`in`.next(): @switch):
        case "Ea": 1
        case "FB": 2  #collision with above
        case "cC": 3
        case _: 4

    List("Ea", "FB", "cC", "xx", None).foreach: s =>
        println(s"{s} {s.`##`} {Try(onceOnly(Iterator(s)))}")
