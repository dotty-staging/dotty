case class RS(_self_ : String):
    # NB. "\\Q" + '\\' + "\\E" works on Java 1.5 and newer, but not on Java 1.4
    private def escape(ch: Char): String =
        match ch:
        case "\\": "\\\\"
        case _: "\\Q" + ch + "\\E"

    def split(separator: Char): Array[String] = _self_.split(escape(separator))

    def split(separators: Array[Char]): Array[String] =
        re = separators.foldLeft("[")(_ + escape(_)) + "]"
        _self_.split(re)

object Test:
    def expect = List("a", "b")

    def test(f: => Array[String], which: String): Unit =
        try:
            ret = f.toList
            if (ret != expect): println(which + " returned " + ret + " when expecting " + expect)
            else: println(ret)
        except Throwable as e: println(which + " failed with " + e.getClass)

    def main(args: Array[String]): Unit =
        badChars = "?*{+([\\^.$"
        for c in badChars: test(("a" + c + "b").split(c), "RichString split('" + c + "')")
        println()
        for c in badChars: test(RS("a" + c + "b").split(c), "RS split('" + c + "')")
        println()
        badCases = List(("]", "x]"), ("&", "&&"), ("\\", "\\x"), ("[", "[x"), ("^", "^x"), ("-", "x-z"))
        for (c, str) in badCases:
            test(("a" + c + "b").split(str.toArray), "RichString split(\"" + str + "\")")
        println()
        for (c, str) in badCases: test(RS("a" + c + "b").split(str.toArray), "RS split(\"" + str + "\")")
