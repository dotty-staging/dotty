from .language.experimental import dedentedStringLiterals

@main def Test =
    plain = "hello\nworld!"
    println(s"[{plain}]")
    foo = 3.5
    interpolated = s"{foo} is\n{"three"}"
    println(s"[{interpolated}]")
    extra = "this is a\n''' string"
    println(s"[{extra}]")
    extraI = s"this is a\n''' string {foo}"
    println(s"[{extraI}]")
    extraDouble = s"\"\n    this is a\n    ''' string {foo}\n    \""
    println(s"[{extraDouble}]")
    empty = ""
    println(s"[{empty}]")
