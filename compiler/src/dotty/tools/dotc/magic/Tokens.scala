package dotty.tools
package dotc
package magic

import collection.immutable.BitSet
import core.Decorators.*
import core.StdNames.nme
import dotty.tools.dotc.core.Names.*

object Tokens:

  type Token = Int
  type TokenSet = BitSet

  val tokenString, debugString: Array[String | Null] = new Array[String | Null](maxToken + 1)

  def enter(token: Token, str: String, debugStr: String = ""): Unit = {
    assert(tokenString(token) == null, token)
    tokenString(token) = str
    debugString(token) = if (debugStr.isEmpty) str else debugStr
  }

  /** special tokens */
  inline val minToken = EMPTY
  inline val EMPTY = 0;             enter(EMPTY, "<empty>") // a missing token, used in lookahead
  inline val ERROR = 1;             enter(ERROR, "erroneous token") // an erroneous token
  inline val EOF = 2;               enter(EOF, "eof")

  /** literals */
  inline val INTLIT = 4;            enter(INTLIT, "integer literal")
  inline val DECILIT = 5;           enter(DECILIT, "decimal literal")
  inline val EXPOLIT = 6;           enter(EXPOLIT, "floating point literal")
  inline val STRINGLIT = 7;         enter(STRINGLIT, "string literal")
  inline val STRINGPART = 8;        enter(STRINGPART, "string literal", "string literal part")
  inline val INTERPOLATIONID = 9;   enter(INTERPOLATIONID, "string interpolator")

  /** identifiers */
  inline val IDENTIFIER = 10;       enter(IDENTIFIER, "identifier")
  inline val BACKQUOTED_IDENT = 11; enter(BACKQUOTED_IDENT, "identifier", "backquoted ident")

  /** special symbols */
  inline val COMMA = 13;            enter(COMMA, "','")
  inline val SEMI = 14;             enter(SEMI, "';'")
  inline val DOT = 15;              enter(DOT, "'.'")
  inline val NEWLINE = 16;          enter(NEWLINE, "end of statement", "new line")

  /** alphabetic keywords */
  inline val firstAlphaKW = AND
  inline val AND = 20;              enter(AND, "and")
  inline val AS = 21;               enter(AS, "as")
  inline val BREAK = 22;            enter(BREAK, "break")
  inline val CASE = 23;             enter(CASE, "case")
  inline val CLASS = 24;            enter(CLASS, "class")
  inline val CONTINUE = 25;         enter(CONTINUE, "continue")
  inline val DEF = 26;              enter(DEF, "def")
  inline val DERIVE = 27;           enter(DERIVE, "derive")
  inline val ELIF = 28;             enter(ELIF, "elif")
  inline val ELSE = 29;             enter(ELSE, "else")
  inline val ENUM = 30;             enter(ENUM, "enum")
  inline val EXCEPT = 31;           enter(EXCEPT, "except")
  inline val EXPORT = 32;           enter(EXPORT, "export")
  inline val EXTENDS = 33;          enter(EXTENDS, "extends")
  inline val EXTENSION = 34;        enter(EXTENSION, "extension")
  inline val FALSE = 35;            enter(FALSE, "False")
  inline val FINALLY = 36;          enter(FINALLY, "finally")
  inline val FOR = 37;              enter(FOR, "for")
  inline val FROM = 38;             enter(FROM, "from")
  inline val IF = 39;               enter(IF, "if")
  inline val IN = 40;               enter(IN, "in")
  inline val IS = 41;               enter(IS, "is")
  inline val IMPORT = 42;           enter(IMPORT, "import")
  inline val MATCH = 43;            enter(MATCH, "match")
  inline val NEW = 44;              enter(NEW, "new")
  inline val NOT = 45;              enter(NOT, "not")
  inline val NONE = 46;             enter(NONE, "None")
  inline val OBJECT = 47;           enter(OBJECT, "object")
  inline val OR = 48;               enter(OR, "or")
  inline val PRIVATE = 49;          enter(PRIVATE, "private")
  inline val PROTECTED = 50;        enter(PROTECTED, "protected")
  inline val RAISE = 51;            enter(RAISE, "raise")
  inline val RETURN = 52;           enter(RETURN, "return")
  inline val SELF = 53;             enter(SELF, "self")
  inline val SUPER = 54;            enter(SUPER, "super")
  inline val TRAIT = 55;            enter(TRAIT, "trait")
  inline val TRUE = 56;             enter(TRUE, "True")
  inline val TRY = 57;              enter(TRY, "try")
  inline val TYPE = 58;             enter(TYPE, "type")
  inline val USES = 59;             enter(USES, "uses")
  inline val USING = 60;            enter(USING, "using")
  inline val VAL = 61;              enter(VAL, "val")
  inline val VAR = 62;              enter(VAR, "var")
  inline val WHILE = 63;            enter(WHILE, "while")
  inline val WITH = 64;             enter(WITH, "with")
  inline val lastAlphaKW = WITH

  /** symbolic keywords */
  inline val firstSymbolKW = COLON
  inline val COLON = 68;            enter(COLON, ":")
  inline val EQUALS = 69;           enter(EQUALS, "=")
  inline val THINARROW = 70;        enter(THINARROW, "->")
  inline val ARROW = 71;            enter(ARROW, "=>")
  inline val THINCTXARROW = 72;     enter(THINCTXARROW, "?->")
  inline val CTXARROW = 73;         enter(CTXARROW, "?=>")
  inline val SUBTYPE = 74;          enter(SUBTYPE, "<:")
  inline val SUPERTYPE = 75;        enter(SUPERTYPE, ">:")
  inline val ASSIGN = 76;           enter(ASSIGN, ":=")
  inline val USCORE = 77;           enter(USCORE, "_")
  inline val AT = 78;               enter(AT, "@")
  inline val lastSymbolKW = AT

  /** parentheses */
  inline val firstParen = LPAREN
  inline val LPAREN = 80;           enter(LPAREN, "'('")
  inline val RPAREN = 81;           enter(RPAREN, "')'")
  inline val LBRACKET = 82;         enter(LBRACKET, "'['")
  inline val RBRACKET = 83;         enter(RBRACKET, "']'")
  inline val LBRACE = 84;           enter(LBRACE, "'{'")
  inline val RBRACE = 85;           enter(RBRACE, "'}'")
  inline val INDENT = 86;           enter(INDENT, "indent")
  inline val DEDENT = 87;           enter(DEDENT, "dedent")
  inline val lastParen = DEDENT
  inline val maxToken = lastParen

  def buildKeywordMap(keywords: TokenSet): Map[SimpleName, Token] =
    val pairs =
      for
        kw <- keywords.iterator
        ts = tokenString(kw)
        if ts != null && !ts.contains(' ')
      yield
        (termName(ts.nn), kw)
    pairs.toMap

  def tokenRange(lo: Int, hi: Int): TokenSet = BitSet(lo to hi *)

  final val alphaKeywords: TokenSet = tokenRange(firstAlphaKW, lastAlphaKW)
  final val symbolicKeywords: TokenSet = tokenRange(firstSymbolKW, lastSymbolKW)
  final val keywords: TokenSet = alphaKeywords | symbolicKeywords

  def isKeyword(token: Token): Boolean = keywords.contains(token)

  final val identifierTokens: TokenSet = BitSet(IDENTIFIER, BACKQUOTED_IDENT)

  def isIdentifier(token : Int): Boolean =
    token >= IDENTIFIER && token <= BACKQUOTED_IDENT

  final val simpleLiteralTokens: TokenSet =
    tokenRange(INTLIT, STRINGLIT) | BitSet(TRUE, FALSE, NONE)

  final val literalTokens: TokenSet =
    simpleLiteralTokens | BitSet(INTERPOLATIONID)

  final val atomicExprTokens: TokenSet =
    literalTokens | identifierTokens | BitSet(USCORE, SELF, SUPER, RETURN)

  final val openParensTokens = BitSet(LBRACE, LPAREN, LBRACKET)

  final val canStartInfixExprTokens =
    atomicExprTokens | openParensTokens | BitSet(NEW)

  final val canStartExprTokens: TokenSet =
    canStartInfixExprTokens | BitSet(INDENT, IF, WHILE, FOR, TRY, RAISE, WITH, MATCH, NOT)

  final val canStartPathTokens: TokenSet =
    BitSet(IDENTIFIER, BACKQUOTED_IDENT, SELF, SUPER)

  final val canStartTypeTokens: TokenSet =
    canStartPathTokens | BitSet(LPAREN, LBRACE)

  final val canStartInfixExprOrTypeTokens = canStartInfixExprTokens | canStartTypeTokens
    | BitSet() // to fool the Magic translator not to turn this into an inline val

  final val dclIntroTokens: TokenSet = BitSet(DEF, VAL, VAR, TYPE)

  final val defIntroTokens: TokenSet =
    dclIntroTokens | BitSet(PRIVATE, PROTECTED, AT, CLASS, TRAIT, OBJECT, ENUM)

  final val arrowTokens: TokenSet = BitSet(ARROW, CTXARROW, THINARROW, THINCTXARROW)

  final val modifierTokens: TokenSet = BitSet(PRIVATE, PROTECTED)

  final val modifierTokensOrCase: TokenSet = modifierTokens | BitSet(CASE)

  final val modifierFollowers = modifierTokensOrCase | defIntroTokens
    | BitSet() // to fool the Magic translator not to turn this into an inline val

  /** Is token only legal as start of statement (eof also included)? */
  final val mustStartStatTokens: TokenSet = defIntroTokens | modifierTokens | BitSet(IMPORT, EXPORT, FROM, USES, DERIVE)

  final val canEndStatSeqTokens =
    BitSet(DEDENT, EOF, RPAREN, RBRACE, RBRACKET, ELIF, ELSE, EXCEPT, FINALLY)

  final val canStartStatTokens: TokenSet =
    canStartExprTokens | defIntroTokens | modifierTokens
    | BitSet(AT, CASE, IMPORT, EXPORT, FROM, BREAK, CONTINUE, EXTENSION, DERIVE, USES)

  final val canEndStatTokens: TokenSet =
      atomicExprTokens | BitSet(TYPE, NEW, RPAREN, RBRACE, RBRACKET, DEDENT, BREAK, CONTINUE, RAISE)

  final val numericLitTokens: TokenSet = BitSet(INTLIT, DECILIT, EXPOLIT)

  final val statCtdTokens: BitSet = BitSet(COLON, ELSE, ELIF, EXCEPT, FINALLY)

  final val closingRegionTokens = BitSet(RBRACE, RPAREN, RBRACKET, CASE) | statCtdTokens

  final val acceptDedentTokens = BitSet(RBRACE, RPAREN, RBRACKET) | statCtdTokens

  final val canStartIndentTokens: BitSet =
    BitSet(COLON, EQUALS, ASSIGN, ARROW, CTXARROW)

  final val closingParens = BitSet(RPAREN, RBRACKET, RBRACE)

  /** Tokens that are inserted by the scanner and do not correspond to source text */
  final val syntheticTokens = BitSet(NEWLINE, INDENT, DEDENT, EOF)

  final val softModifierNames = Set(
    nme.ABSTRACTkw, nme.consume, nme.CASEkw, nme.erased, nme.inline, nme.into,
    nme.LAZYkw, nme.opaque, nme.open, nme.OVERRIDEkw, nme.SEALEDkw,
    nme.transparent, nme.update, nme.witness)

  final val symbolicCompareOperatorNames = Set(
    nme.LT, nme.LE, nme.EQ, nme.NE, nme.GT, nme.GE)

  final val paramModifierNames = Set(
    nme.consume, nme.erased, nme.inline, nme.OVERRIDEkw)

  final val prefixOpNames = Set(
    nme.raw.MINUS, nme.raw.PLUS, nme.raw.TILDE)

  def showTokenDetailed(token: Int): String = debugString(token).nn

  def showToken(token: Int): String =
    val str = tokenString(token).nn
    if isKeyword(token) then s"'$str'" else str
end Tokens