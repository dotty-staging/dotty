# package dotty.tools
# package dotc
# package util
from .core.Names import *
from scala.annotation.internal import sharable

object NameTransformer:
    """ Provides functions to encode and decode Scala symbolic names."""
    private val hexArray =
        Array(
            c'0',
            c'1',
            c'2',
            c'3',
            c'4',
            c'5',
            c'6',
            c'7',
            c'8',
            c'9',
            c'A',
            c'B',
            c'C',
            c'D',
            c'E',
            c'F'
        )

    private val nops = 128
    private val ncodes = 26 * 26
    private class OpCodes(val op: Char, val code: String, val next: OpCodes)
    @sharable private val op2code = new Array[String](nops)
    @sharable private val code2op = new Array[OpCodes](ncodes)

    private def enterOp(op: Char, code: String) =
        op2code(op.toInt) := code
        c = (code.charAt(1) - c'a') * 26 + code.charAt(2) - c'a'
        code2op(c.toInt) := new OpCodes(op, code, code2op(c))

    #[ Note: decoding assumes opcodes are only ever lowercase. ]#
    enterOp(c'~', "$tilde")
    enterOp(c'=', "$eq")
    enterOp(c'<', "$less")
    enterOp(c'>', "$greater")
    enterOp(c'!', "$bang")
    enterOp(c'#', "$hash")
    enterOp(c'%', "$percent")
    enterOp(c'^', "$up")
    enterOp(c'&', "$amp")
    enterOp(c'|', "$bar")
    enterOp(c'*', "$times")
    enterOp(c'/', "$div")
    enterOp(c'+', "$plus")
    enterOp(c'-', "$minus")
    enterOp(c':', "$colon")
    enterOp(c'\\', "$bslash")
    enterOp(c'?', "$qmark")
    enterOp(c'@', "$at")

    def encode(name: SimpleName): SimpleName =
        " Replace operator symbols by corresponding expansion strings, and replace\n characters that are not valid Java identifiers by \"\\$u\" followed by the\n character's unicode expansion.\n Note that no attempt is made to escape the use of '\\$' in `name`: blindly\n escaping them might make it impossible to call some platform APIs. This\n unfortunately means that `decode(encode(name))` might not be equal to\n `name`, this is considered acceptable since '\\$' is a reserved character in\n the Scala spec as well as the Java spec."
        var buf: StringBuilder | Null := None
        len = name.length
        var i := 0
        while (i < len):
            c = name(i)
            if (c < nops and (op2code(c.toInt) `ne` None)):
                if (buf `eq` None):
                    buf := new StringBuilder
                    buf.append(name.sliceToString(0, i))
                buf.append(op2code(c.toInt))
                #[ Handle glyphs that are not valid Java/JVM identifiers ]#
            else if (not Character.isJavaIdentifierPart(c)):
                if (buf `eq` None):
                    buf := new StringBuilder
                    buf.append(name.sliceToString(0, i))
                buf.append("$u")
                # avoid `format` which would box the integer, this is hot
                # (`toHexString` is lowercase and doesn't pad with zeroes)
                buf.append(hexArray((c >> 12) & 0xF))
                buf.append(hexArray((c >> 8) & 0xF))
                buf.append(hexArray((c >> 4) & 0xF))
                buf.append(hexArray((c >> 0) & 0xF))
            else if (buf `ne` None): buf.append(c)
            i += 1
        if (buf `eq` None): name else: termName(buf.toString)

    def decode(name: SimpleName): SimpleName =
        """ Replace operator expansions by the operators themselves,
            and decode `$u....` expansions into unicode characters.
        """
        #System.out.println("decode: " + name);//DEBUG
        var buf: StringBuilder | Null := None
        len = name.length
        var i := 0
        while (i < len):
            var ops: OpCodes | Null := None
            var unicode := False
            c = name(i)
            if (c == c'$' and i + 2 < len):
                ch1 = name(i + 1)
                if (c'a' <= ch1 and ch1 <= c'z'):
                    ch2 = name(i + 2)
                    if (c'a' <= ch2 and ch2 <= c'z'):
                        ops := code2op((ch1 - c'a') * 26 + ch2 - c'a')
                        while ((ops `ne` None) and not name.startsWith(ops.code, i)): ops := ops.next
                        if (ops `ne` None):
                            if (buf `eq` None):
                                buf := new StringBuilder
                                buf.append(name.sliceToString(0, i))
                            buf.append(ops.op)
                            i += ops.code.length()
                        #[ Handle the decoding of Unicode glyphs that are
                         * not valid Java/JVM identifiers ]#
                    else if ((len - i) >= 6 and #[ Check that there are enough characters left ]# ch1 == c'u' and ((Character.isDigit(ch2)) or (c'A' <= ch2 and ch2 <= c'F'))):
                        #[ Skip past "$u", next four should be hexadecimal ]#
                        hex = name.sliceToString(i + 2, i + 6)
                        try:
                            str = Integer.parseInt(hex, 16).toChar
                            if (buf `eq` None):
                                buf := new StringBuilder
                                buf.append(name.sliceToString(0, i))
                            buf.append(str)
                            #[ 2 for "$u", 4 for hexadecimal number ]#
                            i += 6
                            unicode := True
                        except NumberFormatException: ()
                        #[ `hex` did not decode to a hexadecimal number, so
                         * do nothing. ]#
            #[ If we didn't see an opcode or encoded Unicode glyph, and the
              buffer is non-empty, write the current character and advance
               one ]#
            if ((ops `eq` None) and not unicode):
                if (buf `ne` None): buf.append(c)
                i += 1
        #System.out.println("= " + (if (buf == null) name else buf.toString()));//DEBUG
        if (buf `eq` None): name else: termName(buf.toString)
