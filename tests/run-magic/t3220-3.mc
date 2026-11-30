object Literals:
    #unicode escapes don't get expanded in comments
    def comment = "comment"  #\u000A is the bomb
    #unicode escapes work in string
    def inString = "\n"
    def inTripleQuoted = "\\u000A"
    def inRawInterpolation = r"\u000A"
    def inRawTripleQuoted = r"\u000A"
    def inChar = "\n"
    def `in backtick quoted identifier` = "bueno"
    #unicode escapes preceded by an odd number of backslash characters
    #are not processed iff the backslashes themselves are escaped
    def after2slashestriple = "\\\\u0040"
    def after2slashesplain = "\\u0040"
    def after2slashesraw = r"\\u0040"
    def after2slashess = s"\\u0040"

    def firstFailure =
        ("\"" + "([^\"\\x00-\\x1F\\x7F\\\\]|\\\\[\\\\'\"bfnrt]|\\\\u[a-fA-F0-9]{4})*" + "\"")

    def badString = "bad\\"
    def escapedQuotesInInterpolation = s"\u0022_\u0022"
    def escapedQuotesInSingleQuotedString = "\""
    def escapedQuotesInCharLit = "'"

    def processed =
        List(
            ("literal tab in single quoted string", "tab\ttab"),
            ("tab escape char in single quoted string", "tab\ttab"),
            ("tab unicode escape in single quoted string", "tab\ttab"),
            ("literal tab in triple quoted string", "tab\ttab"),
            ("literal tab in triple quoted raw interpolator", r"tab	tab"),
            ("literal tab in single quoted raw interpolator", r"tab	tab"),
            ("literal tab in triple quoted s interpolator", s"tab\ttab"),
            ("literal tab in single quoted s interpolator", s"tab\ttab"),
            ("tab escape char in triple quoted s interpolator", s"tab\ttab"),
            ("tab escape char in single quoted s interpolator", s"tab\ttab"),
            ("tab unicode escape in triple quoted s interpolator", s"tab\u0009tab"),
            ("tab unicode escape in single quoted s interpolator", s"tab\u0009tab")
        )

object Test:
    def main(args: Array[String]): Unit =
        bueono = Literals.`in backtick quoted identifier`
        def printways(ways: List[(String, String)]) = ways.map(_._1).sorted.mkString(", ")

        def printSegment(l: List[(String, String)]) =
            l.groupBy(_._2).toList.foreach:
                case (result, ways):
                    println(s"literals that result in {result}:")
                    ways.foreach:
                        case (x, _): println(x)
                    println()

        print("processed...")
        for case (description, format) in Literals.processed: assert(format == "tab\ttab", description)
        println("OK")
        print("unprocessed...")
        assert("t\\tt".toList == List[Char]("t", "\\", "t", "t"), "tab escape char in triple quoted string")
        assert("tab\\ttab" == r"tab\ttab", "tab escape char in raw interpolator")
        assert("tab\\ttab" == r"tab\ttab", "tab escape char in raw triple quoted interpolator")
        println("OK")
        println("after backslashes")
        println(Literals.after2slashestriple.toList)
        println(Literals.after2slashesplain.toList)
        println(Literals.after2slashesraw.toList)
        println(Literals.after2slashess.toList)
        println(Literals.firstFailure.toList)
        println(Literals.badString.toList)
        asList = List[Char]("\\", "u", "0", "0", "0", "A")
        assert(asList == Literals.inTripleQuoted.toList)
        assert(asList == Literals.inRawInterpolation.toList)
        assert(asList == Literals.inRawTripleQuoted.toList)
