# package dotty.tools
# package dotc
# package parsing
from .collection.immutable import BitSet
from .core.Decorators import *
from .core.StdNames import nme
from .dotty.tools.dotc.core.Names import *

abstract class TokensCommon:
    def maxToken: Int
    type Token = Int
    type TokenSet = BitSet
    open def tokenRange(lo: Int, hi: Int): TokenSet = BitSet(*(lo `to` hi))
    open val tokenString: Array[String | Null] = new Array[String | Null](maxToken + 1)
    open val debugString: Array[String | Null] = new Array[String | Null](maxToken + 1)

    open def enter(token: Int, str: String, debugStr: String = ""): Unit =
        assert(tokenString(token) == None)
        tokenString(token) := str
        debugString(token) := if (debugStr.isEmpty): str else: debugStr

    inline val EMPTY = 0
    """ special tokens"""

    enter(EMPTY, "<empty>")  # a missing token, used in lookahead
    inline val ERROR = 1; enter(ERROR, "erroneous token")  # an erroneous token
    inline val EOF = 2; enter(EOF, "eof")

    inline val CHARLIT = 3
    """ literals"""

    enter(CHARLIT, "character literal")
    inline val INTLIT = 4; enter(INTLIT, "integer literal")
    inline val DECILIT = 5; enter(DECILIT, "number literal")  # with decimal point
    inline val EXPOLIT = 6; enter(EXPOLIT, "number literal with exponent")
    inline val LONGLIT = 7; enter(LONGLIT, "long literal")
    inline val FLOATLIT = 8; enter(FLOATLIT, "float literal")
    inline val DOUBLELIT = 9; enter(DOUBLELIT, "double literal")
    inline val STRINGLIT = 10; enter(STRINGLIT, "string literal")
    inline val STRINGPART = 11; enter(STRINGPART, "string literal", "string literal part")

    #inline val INTERPOLATIONID = 12;  enter(INTERPOLATIONID, "string interpolator")
    #inline val QUOTEID = 13;        enter(QUOTEID, "quoted identifier") // TODO: deprecate

    inline val IDENTIFIER = 14
    """ identifiers"""

    enter(IDENTIFIER, "identifier")

    #inline val BACKQUOTED_IDENT = 15; enter(BACKQUOTED_IDENT, "identifier", "backquoted ident")

    inline val IF = 20
    """ alphabetic keywords"""

    enter(IF, "if")
    inline val FOR = 21; enter(FOR, "for")
    inline val ELSE = 22; enter(ELSE, "else")
    inline val THIS = 23; enter(THIS, "this")
    inline val NULL = 24; enter(NULL, "null")
    inline val NEW = 25; enter(NEW, "new")
    #inline val WITH = 26;             enter(WITH, "with")
    inline val SUPER = 27; enter(SUPER, "super")
    #inline val CASE = 28;             enter(CASE, "case")
    #inline val CASECLASS = 29;        enter(CASECLASS, "case class")
    #inline val CASEOBJECT = 30;       enter(CASEOBJECT, "case object")
    #inline val VAL = 31;              enter(VAL, "val")
    inline val ABSTRACT = 32; enter(ABSTRACT, "abstract")
    inline val FINAL = 33; enter(FINAL, "final")
    inline val PRIVATE = 34; enter(PRIVATE, "private")
    inline val PROTECTED = 35; enter(PROTECTED, "protected")
    inline val OVERRIDE = 36; enter(OVERRIDE, "override")
    #inline val IMPLICIT = 37;         enter(IMPLICIT, "implicit")
    #inline val VAR = 38;              enter(VAR, "var")
    #inline val DEF = 39;              enter(DEF, "def")
    #inline val TYPE = 40;             enter(TYPE, "type")
    inline val EXTENDS = 41; enter(EXTENDS, "extends")
    inline val TRUE = 42; enter(TRUE, "true")
    inline val FALSE = 43; enter(FALSE, "false")
    #inline val OBJECT = 44;           enter(OBJECT, "object")
    inline val CLASS = 45; enter(CLASS, "class")
    inline val IMPORT = 46; enter(IMPORT, "import")
    inline val PACKAGE = 47; enter(PACKAGE, "package")
    #inline val YIELD = 48;            enter(YIELD, "yield")
    inline val DO = 49; enter(DO, "do")
    #inline val TRAIT = 50;            enter(TRAIT, "trait")
    inline val SEALED = 51; enter(SEALED, "sealed")
    inline val THROW = 52; enter(THROW, "throw")
    inline val TRY = 53; enter(TRY, "try")
    inline val CATCH = 54; enter(CATCH, "catch")
    inline val FINALLY = 55; enter(FINALLY, "finally")
    inline val WHILE = 56; enter(WHILE, "while")
    inline val RETURN = 57; enter(RETURN, "return")

    #inline val MATCH = 58;            enter(MATCH, "match")
    #inline val LAZY = 59;             enter(LAZY, "lazy")
    #inline val THEN = 60;             enter(THEN, "then")
    #inline val FORSOME = 61;          enter(FORSOME, "forSome") // TODO: deprecate
    #inline val ENUM = 62;             enter(ENUM, "enum")

    inline val COMMA = 70
    """ special symbols"""

    enter(COMMA, "','")
    inline val SEMI = 71; enter(SEMI, "';'")
    inline val DOT = 72; enter(DOT, "'.'")

    #inline val NEWLINE = 78;          enter(NEWLINE, "end of statement", "new line")
    #inline val NEWLINES = 79;         enter(NEWLINES, "end of statement", "new lines")

    #inline val USCORE = 73;           enter(USCORE, "_")
    inline val COLONop = 74
    """ special keywords"""

    enter(COLONop, ":")  # a stand-alone `:`, see also COLONfollow
    inline val EQUALS = 75; enter(EQUALS, "=")
    #inline val LARROW = 76;           enter(LARROW, "<-")
    #inline val ARROW = 77;            enter(ARROW, "=>")
    #inline val SUBTYPE = 80;          enter(SUBTYPE, "<:")
    #inline val SUPERTYPE = 81;        enter(SUPERTYPE, ">:")
    #inline val HASH = 82;             enter(HASH, "#")
    inline val AT = 83; enter(AT, "@")
    #inline val VIEWBOUND = 84;        enter(VIEWBOUND, "<%")

    val keywords: TokenSet
    open def isKeyword(token: Token): Boolean = keywords `contains` token

    inline val LPAREN = 91
    """ parentheses"""

    enter(LPAREN, "'('")
    inline val RPAREN = 92; enter(RPAREN, "')'")
    inline val LBRACKET = 93; enter(LBRACKET, "'['")
    inline val RBRACKET = 94; enter(RBRACKET, "']'")
    inline val LBRACE = 95; enter(LBRACE, "'{'")
    inline val RBRACE = 96; enter(RBRACE, "'}'")
    inline val INDENT = 97; enter(INDENT, "indent")
    inline val OUTDENT = 98; enter(OUTDENT, "unindent")
    inline val firstParen = LPAREN
    inline val lastParen = OUTDENT

    open def buildKeywordMap(keywords: TokenSet): Map[SimpleName, Token] =
        pairs =
            [(termName(ts.nn), kw) for kw in keywords.iterator for ts = tokenString(kw) if ts != None and not ts.contains(c' ')]

        pairs.toMap
