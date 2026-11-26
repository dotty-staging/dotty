from .util.matching import *

object Test:
    def main(args: Array[String]): Unit =
        replacementMatching
        groupsMatching

    def replacementMatching: Unit =
        regex = "\\$\\{(.+?)\\}".r

        replaced =
            regex.replaceAllIn("Replacing: ${main}. And another method: ${foo}.", (m: util.matching.Regex.Match) =>
                identifier = m.group(1)
                identifier
            )

        assert(replaced == "Replacing: main. And another method: foo.")
        regex3 = "\\$\\{(.+?)\\}".r

        replaced3 =
            regex3.replaceSomeIn("Replacing: ${main}. And another: ${foo}.", (m: util.matching.Regex.Match) =>
                id = m.group(1)
                if (id.startsWith("m")): Some(id) else: `None`
            )

        assert(replaced3 == "Replacing: main. And another: ${foo}.")

    def groupsMatching: Unit =
        Date = "(\\d+)/(\\d+)/(\\d+)".r
        for case Regex.Groups(a, b, c) in Date `findFirstMatchIn` "1/1/2001 marks the start of the millennium. 31/12/2000 doesn't.":
            assert(a == "1")
            assert(b == "1")
            assert(c == "2001")
        for case Regex.Groups(a, b, c) in (Date `findAllIn` "1/1/2001 marks the start of the millennium. 31/12/2000 doesn't.").matchData:
            assert(a == "1" or a == "31")
            assert(b == "1" or b == "12")
            assert(c == "2001" or c == "2000")
