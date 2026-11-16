# package dotty.tools
# package dotc
# package parsing
from collection.immutable import BitSet
from core.Decorators import *
from core.StdNames import nme
from dotty.tools.dotc.core.Names import *

trait TokensCommon:
    def maxToken: Int
    type Token = Int
    type TokenSet = BitSet
    def tokenRange(lo: Int, hi: Int): TokenSet = BitSet(*(lo `to` hi))
    val tokenString: Array[String | Null] = new Array[String | Null](maxToken + 1)
    val debugString: Array[String | Null] = new Array[String | Null](maxToken + 1)

    def enter(token: Int, str: String, debugStr: String = ""): Unit =
        assert(tokenString(token) == None)
        tokenString(token) := str
        debugString(token) := if (debugStr.isEmpty): str else: debugStr

    inline val EMPTY = 0
    """ special tokens"""

    enter(EMPTY, "<empty>")  # a missing token, used in lookahead
    inline val ERROR = 1
    enter(ERROR, "erroneous token")  # an erroneous token
    inline val EOF = 2
    enter(EOF, "eof")

    inline val CHARLIT = 3
    """ literals"""

    enter(CHARLIT, "character literal")
    inline val INTLIT = 4
    enter(INTLIT, "integer literal")
    inline val DECILIT = 5
    enter(DECILIT, "number literal")  # with decimal point
    inline val EXPOLIT = 6
    enter(EXPOLIT, "number literal with exponent")
    inline val LONGLIT = 7
    enter(LONGLIT, "long literal")
    inline val FLOATLIT = 8
    enter(FLOATLIT, "float literal")
    inline val DOUBLELIT = 9
    enter(DOUBLELIT, "double literal")
    inline val STRINGLIT = 10
    enter(STRINGLIT, "string literal")
    inline val STRINGPART = 11
    enter(STRINGPART, "string literal", "string literal part")

    #inline val INTERPOLATIONID = 12;  enter(INTERPOLATIONID, "string interpolator")
    #inline val QUOTEID = 13;        enter(QUOTEID, "quoted identifier") // TODO: deprecate

    inline val IDENTIFIER = 14
    """ identifiers"""

    enter(IDENTIFIER, "identifier")

    #inline val BACKQUOTED_IDENT = 15; enter(BACKQUOTED_IDENT, "identifier", "backquoted ident")

    inline val IF = 20
    """ alphabetic keywords"""

    enter(IF, "if")
    inline val FOR = 21
    enter(FOR, "for")
    inline val ELSE = 22
    enter(ELSE, "else")
    inline val THIS = 23
    enter(THIS, "this")
    inline val NULL = 24
    enter(NULL, "null")
    inline val NEW = 25
    enter(NEW, "new")
    #inline val WITH = 26;             enter(WITH, "with")
    inline val SUPER = 27
    enter(SUPER, "super")
    #inline val CASE = 28;             enter(CASE, "case")
    #inline val CASECLASS = 29;        enter(CASECLASS, "case class")
    #inline val CASEOBJECT = 30;       enter(CASEOBJECT, "case object")
    #inline val VAL = 31;              enter(VAL, "val")
    inline val ABSTRACT = 32
    enter(ABSTRACT, "abstract")
    inline val FINAL = 33
    enter(FINAL, "final")
    inline val PRIVATE = 34
    enter(PRIVATE, "private")
    inline val PROTECTED = 35
    enter(PROTECTED, "protected")
    inline val OVERRIDE = 36
    enter(OVERRIDE, "override")
    #inline val IMPLICIT = 37;         enter(IMPLICIT, "implicit")
    #inline val VAR = 38;              enter(VAR, "var")
    #inline val DEF = 39;              enter(DEF, "def")
    #inline val TYPE = 40;             enter(TYPE, "type")
    inline val EXTENDS = 41
    enter(EXTENDS, "extends")
    inline val TRUE = 42
    enter(TRUE, "true")
    inline val FALSE = 43
    enter(FALSE, "false")
    #inline val OBJECT = 44;           enter(OBJECT, "object")
    inline val CLASS = 45
    enter(CLASS, "class")
    inline val IMPORT = 46
    enter(IMPORT, "import")
    inline val PACKAGE = 47
    enter(PACKAGE, "package")
    #inline val YIELD = 48;            enter(YIELD, "yield")
    inline val DO = 49
    enter(DO, "do")
    #inline val TRAIT = 50;            enter(TRAIT, "trait")
    inline val SEALED = 51
    enter(SEALED, "sealed")
    inline val THROW = 52
    enter(THROW, "throw")
    inline val TRY = 53
    enter(TRY, "try")
    inline val CATCH = 54
    enter(CATCH, "catch")
    inline val FINALLY = 55
    enter(FINALLY, "finally")
    inline val WHILE = 56
    enter(WHILE, "while")
    inline val RETURN = 57
    enter(RETURN, "return")

    #inline val MATCH = 58;            enter(MATCH, "match")
    #inline val LAZY = 59;             enter(LAZY, "lazy")
    #inline val THEN = 60;             enter(THEN, "then")
    #inline val FORSOME = 61;          enter(FORSOME, "forSome") // TODO: deprecate
    #inline val ENUM = 62;             enter(ENUM, "enum")

    inline val COMMA = 70
    """ special symbols"""

    enter(COMMA, "','")
    inline val SEMI = 71
    enter(SEMI, "';'")
    inline val DOT = 72
    enter(DOT, "'.'")

    #inline val NEWLINE = 78;          enter(NEWLINE, "end of statement", "new line")
    #inline val NEWLINES = 79;         enter(NEWLINES, "end of statement", "new lines")

    #inline val USCORE = 73;           enter(USCORE, "_")
    inline val COLONop = 74
    """ special keywords"""

    enter(COLONop, ":")  # a stand-alone `:`, see also COLONfollow
    inline val EQUALS = 75
    enter(EQUALS, "=")
    #inline val LARROW = 76;           enter(LARROW, "<-")
    #inline val ARROW = 77;            enter(ARROW, "=>")
    #inline val SUBTYPE = 80;          enter(SUBTYPE, "<:")
    #inline val SUPERTYPE = 81;        enter(SUPERTYPE, ">:")
    #inline val HASH = 82;             enter(HASH, "#")
    inline val AT = 83
    enter(AT, "@")
    #inline val VIEWBOUND = 84;        enter(VIEWBOUND, "<%")

    val keywords: TokenSet
    def isKeyword(token: Token): Boolean = keywords `contains` token

    inline val LPAREN = 91
    """ parentheses"""

    enter(LPAREN, "'('")
    inline val RPAREN = 92
    enter(RPAREN, "')'")
    inline val LBRACKET = 93
    enter(LBRACKET, "'['")
    inline val RBRACKET = 94
    enter(RBRACKET, "']'")
    inline val LBRACE = 95
    enter(LBRACE, "'{'")
    inline val RBRACE = 96
    enter(RBRACE, "'}'")
    inline val INDENT = 97
    enter(INDENT, "indent")
    inline val OUTDENT = 98
    enter(OUTDENT, "unindent")
    inline val firstParen = LPAREN
    inline val lastParen = OUTDENT

    def buildKeywordMap(keywords: TokenSet): Map[SimpleName, Token] =
        pairs =
            [(termName(ts.nn), kw) for kw in keywords.iterator for ts = tokenString(kw) if ts != None and not ts.contains(" ")]

        pairs.toMap

object Tokens extends TokensCommon:
    inline val minToken = EMPTY
    def maxToken: Int = XMLSTART
    inline val INTERPOLATIONID = 12
    enter(INTERPOLATIONID, "string interpolator")
    inline val QUOTEID = 13
    enter(QUOTEID, "quoted identifier")  # TODO: deprecate
    inline val BACKQUOTED_IDENT = 15
    enter(BACKQUOTED_IDENT, "identifier", "backquoted ident")
    val identifierTokens: TokenSet = BitSet(IDENTIFIER, BACKQUOTED_IDENT)
    def isIdentifier(token: Int): Boolean = token >= IDENTIFIER and token <= BACKQUOTED_IDENT

    inline val WITH = 26
    """ alphabetic keywords"""

    enter(WITH, "with")
    inline val CASE = 28
    enter(CASE, "case")
    inline val CASECLASS = 29
    enter(CASECLASS, "case class")
    inline val CASEOBJECT = 30
    enter(CASEOBJECT, "case object")
    inline val VAL = 31
    enter(VAL, "val")
    inline val IMPLICIT = 37
    enter(IMPLICIT, "implicit")
    inline val VAR = 38
    enter(VAR, "var")
    inline val DEF = 39
    enter(DEF, "def")
    inline val TYPE = 40
    enter(TYPE, "type")
    inline val OBJECT = 44
    enter(OBJECT, "object")
    inline val YIELD = 48
    enter(YIELD, "yield")
    inline val TRAIT = 50
    enter(TRAIT, "trait")
    #inline val SEALED = 51;           enter(SEALED, "sealed")
    inline val MATCH = 58
    enter(MATCH, "match")
    inline val LAZY = 59
    enter(LAZY, "lazy")
    inline val THEN = 60
    enter(THEN, "then")
    inline val FORSOME = 61
    enter(FORSOME, "forSome")  # TODO: deprecate
    inline val ENUM = 62
    enter(ENUM, "enum")
    inline val GIVEN = 63
    enter(GIVEN, "given")
    inline val EXPORT = 64
    enter(EXPORT, "export")
    inline val MACRO = 65
    enter(MACRO, "macro")  # TODO: remove
    inline val END = 66
    enter(END, "end")

    inline val NEWLINE = 78
    """ special symbols"""

    enter(NEWLINE, "end of statement", "new line")
    inline val NEWLINES = 79
    enter(NEWLINES, "end of statement", "new lines")

    inline val USCORE = 73
    """ special keywords"""

    enter(USCORE, "_")
    inline val LARROW = 76
    enter(LARROW, "<-")
    inline val ARROW = 77
    enter(ARROW, "=>")
    inline val SUBTYPE = 80
    enter(SUBTYPE, "<:")
    inline val SUPERTYPE = 81
    enter(SUPERTYPE, ">:")
    inline val HASH = 82
    enter(HASH, "#")
    inline val VIEWBOUND = 84
    enter(VIEWBOUND, "<%")
    inline val TLARROW = 85
    enter(TLARROW, "=>>")
    inline val CTXARROW = 86
    enter(CTXARROW, "?=>")
    inline val QUOTE = 87
    enter(QUOTE, "'")
    inline val COLONfollow = 88
    enter(COLONfollow, ":")
    # A `:` following an alphanumeric identifier or one of the tokens in colonEOLPredecessors
    inline val COLONeol = 89
    enter(COLONeol, ":", ": at eol")
    # A `:` recognized as starting an indentation block
    inline val SELFARROW = 90
    enter(SELFARROW, "=>")  # reclassified ARROW following self-type
    inline val ENDlambda = 99
    enter(ENDlambda, "end of single-line lambda")

    inline val XMLSTART = 100
    """ XML mode"""

    enter(XMLSTART, "$XMLSTART$<")  # TODO: deprecate
    val alphaKeywords: TokenSet = tokenRange(IF, END)
    val symbolicKeywords: TokenSet = tokenRange(USCORE, CTXARROW)
    val keywords: TokenSet = alphaKeywords | symbolicKeywords
    val allTokens: TokenSet = tokenRange(minToken, maxToken)
    val simpleLiteralTokens: TokenSet = tokenRange(CHARLIT, STRINGLIT) | BitSet(TRUE, FALSE)
    val literalTokens: TokenSet = simpleLiteralTokens | BitSet(INTERPOLATIONID, QUOTEID, NULL)  # TODO: drop QUOTEID when symbol literals are gone

    val atomicExprTokens: TokenSet =
        literalTokens | identifierTokens | BitSet(USCORE, NULL, THIS, SUPER, TRUE, FALSE, RETURN, QUOTEID, XMLSTART)

    val openParensTokens = BitSet(LBRACE, LPAREN, LBRACKET)
    val canStartInfixExprTokens = atomicExprTokens | openParensTokens | BitSet(QUOTE, NEW)

    val canStartExprTokens3: TokenSet =
        canStartInfixExprTokens | BitSet(INDENT, IF, WHILE, FOR, TRY, THROW)

    val canStartExprTokens2: TokenSet = canStartExprTokens3 | BitSet(DO)

    val canStartInfixTypeTokens: TokenSet =
        literalTokens | identifierTokens | BitSet(THIS, SUPER, USCORE, LPAREN, LBRACE, AT)

    val canStartTypeTokens: TokenSet = canStartInfixTypeTokens | BitSet(LBRACE)
    val canStartPatternTokens = atomicExprTokens | openParensTokens | BitSet(USCORE, QUOTE)

    val canFollowSimpleTypeTokens =
        BitSet(
            AT,
            WITH,
            COLONop,
            COLONfollow,
            COLONeol,
            LBRACE,
            IDENTIFIER,
            BACKQUOTED_IDENT,
            ARROW,
            CTXARROW,
            MATCH,
            FORSOME
        )

    val templateIntroTokens: TokenSet = BitSet(CLASS, TRAIT, OBJECT, ENUM, CASECLASS, CASEOBJECT)
    val dclIntroTokens: TokenSet = BitSet(DEF, VAL, VAR, TYPE, GIVEN)
    val defIntroTokens: TokenSet = templateIntroTokens | dclIntroTokens
    val localModifierTokens: TokenSet = BitSet(ABSTRACT, FINAL, SEALED, IMPLICIT, LAZY)
    val accessModifierTokens: TokenSet = BitSet(PRIVATE, PROTECTED)
    val modifierTokens: TokenSet = localModifierTokens | accessModifierTokens | BitSet(OVERRIDE)
    val modifierTokensOrCase: TokenSet = modifierTokens | BitSet(CASE)
    val modifierFollowers = modifierTokens | defIntroTokens

    val mustStartStatTokens: TokenSet =
        defIntroTokens | modifierTokens | BitSet(IMPORT, EXPORT, PACKAGE)
    """ Is token only legal as start of statement (eof also included)?"""

    val canStartStatTokens2: TokenSet =
        canStartExprTokens2 | mustStartStatTokens | BitSet(AT, CASE, END)
    # END is included since it might be tested before being converted back to IDENTIFIER

    val canStartStatTokens3: TokenSet =
        canStartExprTokens3 | mustStartStatTokens | BitSet(AT, CASE, END)

    val canEndStatTokens: TokenSet =
        atomicExprTokens | BitSet(TYPE, GIVEN, RPAREN, RBRACE, RBRACKET, OUTDENT, ENDlambda)

    val stopScanTokens: BitSet =
        """ Tokens that stop a lookahead scan search for a `<-`, `then`, or `do`.
            Used for disambiguating between old and new syntax.
        """
        mustStartStatTokens | BitSet(IF, ELSE, WHILE, DO, FOR, YIELD, NEW, TRY, CATCH, FINALLY, THROW, RETURN, MATCH, SEMI, EOF)

    val numericLitTokens: TokenSet = BitSet(INTLIT, DECILIT, EXPOLIT, LONGLIT, FLOATLIT, DOUBLELIT)
    val statCtdTokens: BitSet = BitSet(THEN, ELSE, DO, CATCH, FINALLY, YIELD, MATCH)
    val closingRegionTokens = BitSet(RBRACE, RPAREN, RBRACKET, CASE) | statCtdTokens
    val acceptOutdentTokens = BitSet(RBRACE, RPAREN, RBRACKET) | statCtdTokens

    val canStartIndentTokens: BitSet =
        statCtdTokens | BitSet(COLONeol, WITH, EQUALS, ARROW, CTXARROW, LARROW, WHILE, TRY, FOR, IF, THROW, RETURN)

    val startParamTokens: BitSet = modifierTokens | BitSet(VAL, VAR, AT)
    """ Faced with the choice between a type and a formal parameter, the following
        tokens determine it's a formal parameter.
    """

    val scala3keywords = BitSet(ENUM, GIVEN)

    val endMarkerTokens =
        identifierTokens | BitSet(IF, WHILE, FOR, MATCH, TRY, NEW, THROW, GIVEN, VAL, THIS)

    val colonEOLPredecessors = BitSet(RPAREN, RBRACKET, BACKQUOTED_IDENT, THIS, SUPER, NEW)
    val canStartCaptureSetContentsTokens = BitSet(IDENTIFIER, BACKQUOTED_IDENT, THIS, RBRACE)
    val closingParens = BitSet(RPAREN, RBRACKET, RBRACE)
    val softModifierNames = Set(nme.inline, nme.into, nme.opaque, nme.open, nme.transparent, nme.infix)
    # Note: update, consume and erased are missing here since they are only modifiers under some import

    def showTokenDetailed(token: Int): String = debugString(token).nn

    def showToken(token: Int): String =
        str = tokenString(token).nn
        if isKeyword(token) or token == COLONfollow or token == COLONeol: s"'{str}'" else: str
