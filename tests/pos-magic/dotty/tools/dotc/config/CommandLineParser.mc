# package dotty.tools.dotc.config
from java.lang.Character import isWhitespace
from java.nio.file import Files, Paths
from scala.annotation import tailrec
from scala.collection.mutable import ArrayBuffer
from scala.jdk.CollectionConverters import *

object CommandLineParser:
    """ Split a line of text using shell conventions."""
    inline private val DQ = "\""
    inline private val SQ = "'"
    inline private val EOF = -1

    def tokenize(line: String, errorFn: String => Unit): List[String] =
        " Split the line into tokens separated by whitespace.\n\n Single or double quotes can be embedded to preserve internal whitespace:\n\n `\"\"\" echo \"hello, world!\" \"\"\"`   => \"echo\" :: \"hello, world!\" :: Nil\n `\"\"\" echo hello,' 'world! \"\"\"`   => \"echo\" :: \"hello, world!\" :: Nil\n `\"\"\" echo \\\"hello, world!\\\" \"\"\"` => \"echo\" :: \"\\\"hello,\" :: \"world!\\\"\" :: Nil\n\n The embedded quotes are stripped. Escaping backslash is not stripped.\n\n Invoke `errorFn` with a descriptive message if an end quote is missing."
        var accum: List[String] := Nil
        var pos := 0
        var start := 0
        val qpos = new ArrayBuffer[Int](16)  # positions of paired quotes in current token
        inline def cur = if done: EOF else: (line.charAt(pos): Int)
        inline def bump() = pos += 1
        inline def done = pos >= line.length

        # Skip to the given unescaped end quote; false on no more input.
        def skipToEndQuote(q: Int): Boolean =
            var escaped := False

            def terminal =
                match cur:
                case _ if escaped:
                    escaped := False
                    False
                case "\\":
                    escaped := True
                    False
                case `q` | EOF: True
                case _: False

            while not terminal: bump()
            not done

        # Skip to the next whitespace word boundary; record unescaped embedded quotes; false on missing quote.
        def skipToDelim(): Boolean =
            var escaped := False

            inline def quote() =
                qpos += pos
                bump()

            @tailrec def advance(): Boolean =
                match cur:
                case _ if escaped:
                    escaped := False
                    bump()
                    advance()
                case "\\":
                    escaped := True
                    bump()
                    advance()
                case (DQ | SQ) as q:
                    local:
                        quote()
                        skipToEndQuote(q)
                    and:
                        quote()
                        advance()
                case EOF: True
                case c if isWhitespace(c): True
                case _:
                    bump()
                    advance()

            advance()

        def copyText(): String =
            val buf = new java.lang.StringBuilder
            var p := start
            var i := 0
            while p < pos:
                if i >= qpos.size:
                    buf.append(line, p, pos)
                    p := pos
                else if p == qpos(i):
                    buf.append(line, qpos(i) + 1, qpos(i + 1))
                    p := qpos(i + 1) + 1
                    i += 2
                else:
                    buf.append(line, p, qpos(i))
                    p := qpos(i)
            buf.toString

        # the current token, stripped of any embedded quotes.
        def text(): String =
            val res =
                if qpos.isEmpty: line.substring(start, pos)
                else if qpos(0) == start and qpos(1) == pos: line.substring(start + 1, pos - 1)
                else: copyText()

            qpos.clear()
            res.nn

        inline def badquote() = errorFn(s"Unmatched quote [{qpos.last}]({line.charAt(qpos.last)})")
        inline def skipWhitespace() = while isWhitespace(cur): bump()

        @tailrec def loop(): List[String] =
            skipWhitespace()
            start := pos
            if done: accum.reverse
            else if not skipToDelim():
                badquote()
                Nil
            else:
                accum ::= text()
                loop()
        end loop

        loop()
    end tokenize

    def tokenize(line: String): List[String] = tokenize(line, x => raise new ParseException(x))

    def expandArg(arg: String): List[String] =
        """ Expands all arguments starting with @ to the contents of the file named like each argument."""
        val path = Paths.get(arg.stripPrefix("@"))
        if not Files.exists(path):
            System.err.println(s"Argument file {path.getFileName} could not be found")
            Nil
        else:
            def stripComment(s: String) =
                match s.indexOf("#"):
                case -1: s
                case i: s.substring(0, i)

            val lines = Files.readAllLines(path)
            val params = lines.asScala.map(stripComment).filter(not _.isEmpty).mkString(" ")
            tokenize(params)

    class ParseException(msg: String) extends RuntimeException(msg)
