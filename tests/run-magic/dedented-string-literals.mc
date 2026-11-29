from .language.experimental import dedentedStringLiterals
from scala.compiletime import constValue

@scala.annotation.compileTimeOnly("compile-time only message") def compileTimeOnlyDedentedMessage: Unit =
    ()

@scala.annotation.implicitNotFound("missing dedented evidence") trait DedentedImplicitNotFound

object Test:
    def check(label: String, actual: String, expected: String): Unit =
        if actual != expected:
            raise AssertionError(s"{label}\nactual:   [{actual}]\nexpected: [{expected}]")

    def main(args: Array[String]): Unit =
        check("basic", "i am cow\nhear me moo", "i am cow\nhear me moo")
        check("noIndent", "i am cow\nhear me moo", "i am cow\nhear me moo")
        check("withIndentPreserved", "  i am cow\n  hear me moo", "  i am cow\n  hear me moo")
        check("empty", "", "")
        check("singleLine", "hello world", "hello world")
        check("blankLines", "line 1\n\nline 3", "line 1\n\nline 3")
        check(
            "deepIndent",
            "      deeply\n      indented\n      content",
            "      deeply\n      indented\n      content"
        )
        check(
            "mixedIndent",
            "  first level\n    second level\n      third level",
            "  first level\n    second level\n      third level"
        )
        check("withTripleQuotes", "'''\ni am cow\n'''", "'''\ni am cow\n'''")
        check("extended5", "''''\ncontent with four quotes\n''''", "''''\ncontent with four quotes\n''''")
        normalized = "line1\nline2"
        assert(not normalized.contains("\r"), "dedented strings should normalize line endings to LF")
        check("normalized", normalized, "line1\nline2")
        check("specialChars", "!\"#$%&()*+,-./:;<=>?@[\\]^_`{|}~", "!\"#$%&()*+,-./:;<=>?@[\\]^_`{|}~")
        check("unicode", "Hello 世界", "Hello 世界")
        check("withTabs", "\ttab indented\n\tcontent here", "\ttab indented\n\tcontent here")
        check("emptyLinesAnywhere", "\ncontent\n\nmore content\n", "\ncontent\n\nmore content\n")
        check(
            "withQuotes",
            "\"double quotes\"\n'single quote'\n''",
            "\"double quotes\"\n'single quote'\n''"
        )
        precise = "  ab\n  cd"
        check("precise", precise, "  ab\n  cd")
        assert(precise.length == 9)
        name = "Alice"
        age = 30
        check("interpolated", s"Hello {name}\nYou are {age} years old", "Hello Alice\nYou are 30 years old")
        check(
            "escapedInterpolated",
            s"Hello $name\nYou are $age years old",
            "Hello $name\nYou are $age years old"
        )
        check("quoteEscapeInterpolated", s"single quote: '\ndollar: $", "single quote: '\ndollar: $")
        check("multipleInterpolations", s"a {name} b {age + 1} c", "a Alice b 31 c")
        check("formatted", f"Value: {age}%05d\nDone", "Value: 00030\nDone")
        check(
            "contentsWithNewline",
            s"{"content with\nnewline"}\nmore text",
            "content with\nnewline\nmore text"
        )
        check("bracedInterpolationThenNewline", s"first {1 + 1}\nsecond", "first 2\nsecond")
        check("nestedInterpolator", s"outer {"inner"}", "outer inner")
        check("nestedInterpolator2", s"outer {s"inner with {1 + 1}"}", "outer inner with 2")
        check("extendedInterpolated", s"''' {name}", "''' Alice")

        def testPattern(s: String): String =
            match s:
            case "test": "matched basic"
            case "other": "matched other"
            case _: "no match"

        check("pattern", testPattern("test"), "matched basic")

        def testInterpolatedPattern(s: String): String =
            match s:
            case s"Hello {_}": "matched greeting"
            case _: "no match"

        check("interpolatedPattern", testInterpolatedPattern("Hello World"), "matched greeting")

        def testPatternTwoLines(s: String): String =
            match s:
            case "line one\nline two": "matched two lines"
            case _: "no match"

        check("patternTwoLines", testPatternTwoLines("line one\nline two"), "matched two lines")

        def testInterpolatedPatternTwoLines(s: String): String =
            match s:
            case s"First: {_}\nSecond: {_}": "matched two line greeting"
            case _: "no match"

        check(
            "interpolatedPatternTwoLines",
            testInterpolatedPatternTwoLines("First: Alice\nSecond: Bob"),
            "matched two line greeting"
        )
        def inFunction = "  function content\n  more content"
        check("inFunction", inFunction, "  function content\n  more content")

        class InClass:
            val inClass = "  class member\n  content"

        check("inClass", (new InClass).inClass, "  class member\n  content")
        list = List("  first", "  second", "  third")
        assert(list == List("  first", "  second", "  third"))
        nested = "prefix" + "  middle" + "suffix"
        check("nestedExpression", nested, "prefix  middlesuffix")

        val typedVal: {"  first line\n    indented line\n  third line"} =
            "  first line\n    indented line\n  third line"

        check("typeAscription", typedVal, "  first line\n    indented line\n  third line")
        valueOfResult = constValue[{"  alpha\n    beta\n  gamma"}]
        check("constValue", valueOfResult, "  alpha\n    beta\n  gamma")
        println("OK")
