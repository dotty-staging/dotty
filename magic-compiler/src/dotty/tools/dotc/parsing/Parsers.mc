# package dotty.tools
# package dotc
# package parsing
from scala.annotation import tailrec
import scala.annotation.threadUnsafe as tu
from scala.collection.mutable import ListBuffer, ArrayBuffer
from scala.collection.immutable import BitSet
from .util import SourceFile, SourcePosition, NoSourcePosition, SrcPos
from .Tokens import *
from .Scanners import *
from .xml.MarkupParsers import MarkupParser
from .core import *
from .Flags import *
from .Contexts import *
from .Names import *
from .NameKinds import WildcardParamName, QualifiedName
from .NameOps import *
from .ast import Positioned, Trees
from .ast.Trees import *
from .ast import untpd
from .StdNames import *
from .util.Spans import *
from .util.chaining import *
from .Constants import *
from .Symbols import NoSymbol
from .Decorators import *
from .util import Chars
from .rewrites.Rewrites import overlapsPatch, patch, unpatch
from .reporting import *
from .reporting.messages import AmbiguousTemplateName, AuxConstructorNeedsNonImplicitParameter, BadErased, ByNameParameterNotSupported, DeprecatedInfixNamedArgumentSyntax, DeprecatedWithOperator, DuplicatePrivateProtectedQualifier, EarlyDefinitionsNotSupported, EmptyCatchAndFinallyBlock, EmptyCatchBlock, ErasedTypesCanOnlyBeFunctionTypes, ExistentialTypesNoLongerSupported, ExpectedStartOfTopLevelDefinition, ExpectedTokenButFound, ExpectedTokenButFoundSoftKeyword, ExpectedTypeBoundOrEquals, FinalLocalDef, IdentifierExpected, IllegalContextBounds, IllegalIdentifier, IllegalLiteral, IllegalStartOfSimplePattern, IllegalStartOfStatement, IllegalStartSimpleExpr, IndentationWarning, InterpolatedStringError, MissingReturnType, MixedLeftAndRightAssociativeOps, RepeatedModifier, SeqWildcardPatternPos, UnboundPlaceholderParameter, UnboundWildcardType, UseOfAnyMethodAsInterpolator, VarArgsParamCannotBeGiven, VarArgsParamMustComeLast, VarValParametersMayNotBeCallByName, YieldOrDoExpectedInForComprehension
from .config import Feature
from .config.Feature import sourceVersion, migrateTo3
from .config.SourceVersion import *
from .config import SourceVersion, MigrationVersion
from .Chars import isWhitespace

object Parsers:
    from .ast.untpd import *
    case class OpInfo(operand: Tree, operator: Ident, offset: Offset)

    enum Location(val inParens: Boolean, val inPattern: Boolean, val inArgs: Boolean):
        case InParens extends Location(True, False, False)
        case InArgs extends Location(True, False, True)
        case InColonArg extends Location(False, False, True)
        case InPattern extends Location(False, True, False)
        case InGuard extends Location(False, False, False)
        case InPatternArgs extends Location(False, True, True)  # InParens not true, since it might be an alternative
        case InBlock extends Location(False, False, False)
        case Elsewhere extends Location(False, False, False)

    enum ParamOwner:
        case Class  # class or trait or enum
        case CaseClass  # case class or enum case
        case Def  # method
        case Type  # type alias or abstract type or polyfunction type/expr
        case Hk  # type parameter (i.e. current parameter is higher-kinded)
        case Given  # given definition
        case ExtensionPrefix  # extension clause, up to and including extension parameter
        case ExtensionFollow  # extension clause, following extension parameter
        def isClass = #[ owner is a class ]# self == Class or self == CaseClass or self == Given
        def takesOnlyUsingClauses = #[ only using clauses allowed for this owner ]# self == Given or self == ExtensionFollow
        def acceptsVariance = self == Class or self == CaseClass or self == Hk

        def acceptsCtxBounds(using Context) =
            not (self == Type or self == Hk) or (sourceVersion.enablesNewGivens and self == Type)

        def acceptsWildcard = self == Type or self == Hk
    end ParamOwner

    enum ParseKind:
        case Expr, Type, Pattern

    type StageKind = Int

    object StageKind:
        val `None` = 0
        val Quoted = 1
        val Spliced = 1 << 1
        val QuotedPattern = 1 << 2

    extension (buf: ListBuffer[Tree]):
        def +++=(x: Tree) =
            match x:
            case (x: Thicket): buf ++= x.trees
            case x: buf += x

    private val InCase: Region => Region = Scanners.InCase(_)
    private val InCond: Region => Region = Scanners.InParens(LPAREN, _)
    private val InFor: Region => Region = Scanners.InBraces(_)

    private val InOldCond: Region => Region =  # old-style Cond to allow indent when InParens, see #22608
        case (p: Scanners.InParens): Scanners.Indented(p.indentWidth, p.prefix, p)
        case r: r

    def unimplementedExpr(using Context): Select = Select(scalaDot(nme.Predef), nme.???)

    abstract class ParserCommon(open val source: SourceFile)(using Context):
        val `in`: ScannerCommon

        #[ ------------- POSITIONS ------------------------------------------- ]#

        open def atSpan[T <: Positioned](span: Span)(t: T): T =
            """ Positions tree.
                If `t` does not have a span yet, set its span to the given one.
            """
            if t.span.isSourceDerived: t
            else:
                match t:
                case (tree: Tree) if tree.isEmpty: t
                case _: t.withSpan(span.union(t.span))

        open def atSpan[T <: Positioned](start: Offset, point: Offset, end: Offset)(t: T): T =
            atSpan(Span(start, end, point))(t)

        open def atSpan[T <: Positioned](start: Offset, point: Offset)(t: T): T =
            """ If the last read offset is strictly greater than `start`, assign tree
                the span from `start` to last read offset, with given point.
                If the last offset is less than or equal to start, the tree `t` did not
                consume any source for its construction. In this case, don't assign a span yet,
                but wait for its span to be determined by `setChildSpans` when the
                parent node is positioned.
            """
            if (`in`.lastOffset > start): atSpan(start, point, `in`.lastOffset)(t) else: t

        open def atSpan[T <: Positioned](start: Offset)(t: T): T = atSpan(start, start)(t)

        inline def atNameSpan[T <: NameTree](start: Offset)(inline tree: => T): T =
            backquoted = `in`.token == BACKQUOTED_IDENT
            atSpan(start, if backquoted: `in`.offset + 1 else: `in`.offset):
                tree.tap(t => if backquoted and not t.hasAttachment(Backquoted): t.pushAttachment(Backquoted, ()))

        open def startOffset(t: Positioned): Int = if (t.span.exists): t.span.start else: `in`.offset
        open def pointOffset(t: Positioned): Int = if (t.span.exists): t.span.point else: `in`.offset
        open def endOffset(t: Positioned): Int = if (t.span.exists): t.span.end else: `in`.lastOffset
        open def nameStart: Offset = if (`in`.token == BACKQUOTED_IDENT): `in`.offset + 1 else: `in`.offset

        open def expectedOffset: Int =
            """ in.offset, except if this is at a new line, in which case `lastOffset` is preferred."""
            current = `in`.sourcePos()
            last = `in`.sourcePos(`in`.lastOffset)
            if (current.line != last.line): `in`.lastOffset else: `in`.offset

        #[ ------------- ERROR HANDLING ------------------------------------------- ]#

        #[protected]# var lastErrorOffset: Int := -1
        """ The offset where the last syntax error was reported, or if a skip to a
            safepoint occurred afterwards, the offset of the safe point.
        """

        open def syntaxError(msg: Message, offset: Int = `in`.offset): Unit =
            """ Issue an error at given offset if beyond last error offset
                and update lastErrorOffset.
            """
            if offset > lastErrorOffset:
                length = if offset == `in`.offset and `in`.name != None: `in`.name.nn.show.length else: 0
                syntaxError(msg, Span(offset, offset + length))
                lastErrorOffset := `in`.offset

        open def syntaxError(msg: Message, span: Span): Unit =
            """ Unconditionally issue an error at given span, without
                updating lastErrorOffset.
            """
            report.error(msg, source.atSpan(span))

    trait OutlineParserCommon extends ParserCommon:
        def accept(token: Int): Int
        def skipBracesHook(): Option[Tree]

        open def skipBraces(): Unit =
            accept(if (`in`.token == INDENT): INDENT else: LBRACE)
            var openBraces := 1
            while (`in`.token != EOF and openBraces > 0):
                skipBracesHook() `getOrElse` local:
                    if (`in`.token == LBRACE or `in`.token == INDENT): openBraces += 1
                    else if (`in`.token == RBRACE or `in`.token == OUTDENT): openBraces -= 1
                    `in`.nextToken()

    open class Parser(source: SourceFile, startFrom: Offset = 0, limit: Offset = -1)(using Context) extends ParserCommon(source):
        """ Parse given interval in the sourcefile, or the whole source file if the
            interval is not defined.
        """
        open val `in`: Scanner = new Scanner(source, startFrom, limit, profile = Profile.current)

        # in.debugTokenStream = true    // uncomment to see the token stream of the standard scanner, but not syntax highlighting

        open def parse(): Tree =
            """ This is the general parse entry point.
                Overridden by ScriptParser
            """
            t = compilationUnit()
            accept(EOF)
            t

        #[ -------------- TOKEN CLASSES ------------------------------------------- ]#

        open def isIdent = `in`.isIdent
        open def isIdent(name: Name) = `in`.isIdent(name)
        open def isPureArrow(name: Name): Boolean = isIdent(name) and Feature.pureFunsEnabled
        open def isPureArrow: Boolean = isPureArrow(nme.PUREARROW) or isPureArrow(nme.PURECTXARROW)

        open def isErased =
            isIdent(nme.erased) and `in`.erasedEnabled and `in`.isSoftModifierInParamModifierPosition

        open def isConsume = isIdent(nme.consume) and Feature.ccEnabled

        open def isNegatedNumber =
            isIdent(nme.raw.MINUS) and numericLitTokens.contains(`in`.lookahead.token)

        open def isSimpleLiteral = simpleLiteralTokens.contains(`in`.token) or isNegatedNumber
        open def isLiteral = literalTokens `contains` `in`.token
        open def isNumericLit = numericLitTokens `contains` `in`.token
        open def isTemplateIntro = templateIntroTokens `contains` `in`.token
        open def isDclIntro = dclIntroTokens `contains` `in`.token
        open def isDclIntroNext = dclIntroTokens `contains` `in`.lookahead.token
        open def isStatSeqEnd = `in`.isNestedEnd or `in`.token == EOF or `in`.token == RPAREN
        open def mustStartStat = mustStartStatTokens `contains` `in`.token

        open def isModifier: Boolean = modifierTokens.contains(`in`.token) or `in`.isSoftModifier
        """ Is current token a hard or soft modifier (in modifier position or not)?"""

        open def isBindingIntro: Boolean =
            `in`.token.matchWith:
                case USCORE: True
                case IDENTIFIER | BACKQUOTED_IDENT: `in`.lookahead.isArrow
                case LPAREN:
                    lookahead = `in`.LookaheadScanner()
                    lookahead.skipParens()
                    lookahead.isArrow
                case _: False
            and not `in`.isSoftModifierInModifierPosition

        open def isExprIntro: Boolean =
            `in`.canStartExprTokens.contains(`in`.token) and not `in`.isSoftModifierInModifierPosition
            and not (isIdent(nme.`extension`) and followingIsExtension())

        open def isDefIntro(allowedMods: BitSet, excludedSoftModifiers: Set[TermName] = Set.empty): Boolean =
            `in`.token == AT or defIntroTokens.contains(`in`.token) or allowedMods.contains(`in`.token)
            or `in`.isSoftModifierInModifierPosition and not excludedSoftModifiers.contains(`in`.name.nn)
        # soft modifiers have a name

        open def isStatSep: Boolean = `in`.isStatSep

        open def isSplice: Boolean =
            """ A '$' identifier is treated as a splice if followed by a `{`.
                A longer identifier starting with `$` is treated as a splice/id combination
                in a quoted block '{...'
            """
            `in`.token == IDENTIFIER and `in`.name.nn(0) == c'$'
            and (if `in`.name.nn.length == 1: `in`.lookahead.token == LBRACE else: (staged & StageKind.Quoted) != 0)

        #[ ------------- ERROR HANDLING ------------------------------------------- ]#

        open def isLeqIndented(offset1: Int, offset2: Int): Boolean =
            """ Is offset1 less or equally indented than offset2?
                This is the case if the characters between the preceding end-of-line and offset1
                are a prefix of the characters between the preceding end-of-line and offset2.
            """
            def recur(idx1: Int, idx2: Int): Boolean =
                idx1 == offset1 or idx2 < offset2 and source(idx1) == source(idx2) and recur(idx1 + 1, idx2 + 1)

            recur(source.startOfLine(offset1), source.startOfLine(offset2))

        open def skip(): Unit =
            """ Skip on error to next safe point."""
            `in`.skip()
            lastErrorOffset := `in`.offset

        open def warning(msg: Message, offset: Int = `in`.offset): Unit =
            report.warning(msg, source.atSpan(Span(offset)))

        open def deprecationWarning(msg: Message, offset: Int = `in`.offset): Unit =
            report.deprecationWarning(msg, source.atSpan(Span(offset)))

        open def incompleteInputError(msg: Message): Unit =
            """ Issue an error at current offset that input is incomplete"""
            if `in`.offset != lastErrorOffset:
                report.incompleteInputError(msg, source.atSpan(Span(`in`.offset)))

        open def syntaxErrorOrIncomplete(msg: Message, offset: Int = `in`.offset): Unit =
            """ If at end of file, issue an incompleteInputError.
                Otherwise issue a syntax error and skip to next safe point.
            """
            if `in`.token == EOF: incompleteInputError(msg)
            else:
                syntaxError(msg, offset)
                skip()

        open def syntaxErrorOrIncomplete(msg: Message, span: Span): Unit =
            if `in`.token == EOF: incompleteInputError(msg)
            else:
                syntaxError(msg, span)
                skip()

        open def accept(token: Int): Int =
            """ Consume one token of the specified type, or
               signal an error if it is not there.

               @return The offset at the start of the token to accept
            """
            offset = `in`.offset
            if `in`.token != token: syntaxErrorOrIncomplete(ExpectedTokenButFound(token, `in`.token))
            if `in`.token == token: `in`.nextToken()
            offset

        open def accept(token: Int, help: String): Int =
            offset = `in`.offset
            if `in`.token != token:
                syntaxErrorOrIncomplete(ExpectedTokenButFound(token, `in`.token, suffix = help))
            if `in`.token == token: `in`.nextToken()
            offset

        open def accept(name: Name): Int =
            offset = `in`.offset
            if not isIdent(name): syntaxErrorOrIncomplete(em"`{name}` expected")
            if isIdent(name): `in`.nextToken()
            offset

        open def acceptColon(): Int =
            offset = `in`.offset
            if `in`.isColon:
                `in`.nextToken()
                offset
            else: accept(COLONop)

        open def acceptStatSep(): Unit =
            " semi = nl {nl} | `;'\n nl  = `\\n' // where allowed"
            if `in`.isNewLine: `in`.nextToken() else: accept(SEMI)

        open def statSepOrEnd[T <: Tree](stats: ListBuffer[T], noPrevStat: Boolean = False, what: String = "statement", altEnd: Token = EOF): Boolean =
            """ Parse statement separators and end markers. Ensure that there is at least
                one statement separator unless the next token terminates a statement sequence.
                @param   stats      the statements parsed so far
                @param   noPrevStat true if there was no immediately preceding statement parsed
                @param   what       a string indicating what kind of statement is parsed
                @param   altEnd     a token that is also considered as a terminator of the statement
                                    sequence (the default `EOF` is already assumed to terminate a statement
                                    sequence).
                @return  true if the statement sequence continues, false if it terminates.
            """
            inline def stopping = False
            inline def continuing = True

            def recur(sepSeen: Boolean, endSeen: Boolean): Boolean =
                if isStatSep:
                    `in`.nextToken()
                    recur(sepSeen = True, endSeen)
                else if `in`.token == END:
                    if endSeen: syntaxError(em"duplicate end marker")
                    checkEndMarker(stats)
                    recur(sepSeen, endSeen = True)
                else if isStatSeqEnd or `in`.token == altEnd: stopping
                else if sepSeen or endSeen: continuing
                else:
                    found = `in`.token
                    statFollows = mustStartStatTokens.contains(found)

                    extra =
                        if `in`.isOperator and Tokens.canStartExprTokens3.contains(`in`.lookahead.token):
                            " - did you intend to apply an infix operator? If so, wrap the right operand in parentheses or in a block."
                        else: ""

                    syntaxError:
                        if noPrevStat: IllegalStartOfStatement(what, isModifier, statFollows)
                        else: em"end of {what} expected but {showToken(found)} found{extra}"
                    if statFollows: stopping  # it's a statement that might be legal in an outer context
                    else:
                        `in`.nextToken()  # needed to ensure progress; otherwise we might cycle forever
                        skip()
                        continuing

            `in`.observeOutdented()
            recur(sepSeen = False, endSeen = False)
        end statSepOrEnd

        open def rewriteNotice(version: SourceVersion = `3.0-migration`, additionalOption: String = "") =
            Message.rewriteNotice("This construct", version, additionalOption)

        open def syntaxVersionError(option: String, span: Span) =
            syntaxError(
                em"This construct is not allowed under {option}.{rewriteNotice(`3.0-migration`, option)}",
                span
            )

        open def rewriteToNewSyntax(span: Span = Span(`in`.offset)): Boolean =
            if `in`.newSyntax:
                if `in`.rewrite: return True
                syntaxVersionError("-new-syntax or -language:future", span)
            False

        open def rewriteToOldSyntax(span: Span = Span(`in`.offset)): Boolean =
            if (`in`.oldSyntax):
                if (`in`.rewrite): return True
                syntaxVersionError("-old-syntax", span)
            False

        open def errorTermTree(start: Offset): Tree =
            end = if `in`.token == OUTDENT: start else: `in`.offset
            atSpan(Span(start, end))(unimplementedExpr)

        private var inFunReturnType := False

        private def fromWithinReturnType[T](body: => T): T =
            saved = inFunReturnType
            try:
                inFunReturnType := True
                body
            finally: inFunReturnType := saved

        private var inClassConstrAnnots := False
        """ A flag indicating we are parsing in the annotations of a primary
            class constructor
        """

        private def fromWithinClassConstr[T](body: => T): T =
            saved = inClassConstrAnnots
            inClassConstrAnnots := True
            try: body
            finally: inClassConstrAnnots := saved

        private var inEnum := False

        private def withinEnum[T](body: => T): T =
            saved = inEnum
            inEnum := True
            try: body
            finally: inEnum := saved

        private var inMatchPattern := False

        private def withinMatchPattern[T](body: => T): T =
            saved = inMatchPattern
            inMatchPattern := True
            try: body
            finally: inMatchPattern := saved

        private var staged := StageKind.`None`

        open def withinStaged[T](kind: StageKind)(op: => T): T =
            saved = staged
            staged |= kind
            try: op
            finally: staged := saved

        #[ ---------- TREE CONSTRUCTION ------------------------------------------- ]#

        open def convertToParams(tree: Tree): List[ValDef] =
            """ Convert tree to formal parameter list"""
            mods =
                if `in`.token == CTXARROW or isPureArrow(nme.PURECTXARROW): Modifiers(Given) else: EmptyModifiers

            match tree:
            case Parens(t): convertToParam(t, mods) :: Nil
            case Tuple(ts): ts.map(convertToParam(_, mods))
            case Typed(Ident(_), _) as t:
                report.errorOrMigrationWarning(
                    em"parentheses are required around the parameter of a lambda{rewriteNotice()}",
                    `in`.sourcePos(),
                    MigrationVersion.Scala2to3
                )
                if MigrationVersion.Scala2to3.needsPatch:
                    patch(source, t.span.startPos, "(")
                    patch(source, t.span.endPos, ")")
                convertToParam(t, mods) :: Nil
            case t: convertToParam(t, mods) :: Nil

        open def convertToParam(tree: Tree, mods: Modifiers): ValDef =
            """ Convert tree to formal parameter"""
            def fail() =
                syntaxError(em"not a legal formal parameter for a function literal", tree.span)
                makeParameter(nme.ERROR, tree, mods)

            match tree:
            case (param: ValDef): param.withMods(param.mods | mods.flags)
            case Ident(name) as id:
                makeParameter(name.asTermName, TypeTree(), mods, isBackquoted = isBackquoted(id)).withSpan:
                    tree.span
            # the following three cases are needed only for 2.x parameters without enclosing parentheses
            case Typed(_, tpt: TypeBoundsTree): fail()
            case Typed(Ident(name) as id, tpt):
                makeParameter(name.asTermName, tpt, mods, isBackquoted = isBackquoted(id)).withSpan(tree.span)
            case _: fail()

        open def convertToTypeId(tree: Tree): Tree =
            """ Convert (qual)ident to type identifier"""
            match tree:
            case Ident(name) as id: cpy.Ident(id)(name.toTypeName)
            case Select(qual, name) as id: cpy.Select(id)(qual, name.toTypeName)
            case _:
                syntaxError(IdentifierExpected(tree.show), tree.span)
                tree

        #[ --------------- PLACEHOLDERS ------------------------------------------- ]#

        var placeholderParams: List[ValDef] := Nil
        """ The implicit parameters introduced by `_` in the current expression.
            Parameters appear in reverse order.
        """

        open def checkNoEscapingPlaceholders[T](op: => T): T =
            savedPlaceholderParams = placeholderParams
            savedLanguageImportContext = `in`.languageImportContext
            placeholderParams := Nil
            try: op
            finally:
                match placeholderParams:
                case vd :: _:
                    if vd.mods.`is`(Erased): syntaxError(BadErased(), vd.span)
                    else: syntaxError(UnboundPlaceholderParameter(), vd.span)
                case _: ()
                placeholderParams := savedPlaceholderParams
                `in`.languageImportContext := savedLanguageImportContext

        open def isWildcard(t: Tree): Boolean =
            match t:
            case Ident(name1): placeholderParams.nonEmpty and name1 == placeholderParams.head.name
            case Typed(t1, _): isWildcard(t1)
            case Annotated(t1, _): isWildcard(t1)
            case Parens(t1): isWildcard(t1)
            case _: False

        open def isWildcardType(t: Tree): Boolean =
            match t:
            case (t: TypeBoundsTree): True
            case Parens(t1): isWildcardType(t1)
            case _: False

        open def rejectWildcardType(t: Tree, fallbackTree: Tree = scalaAny): Tree =
            if (isWildcardType(t)):
                syntaxError(UnboundWildcardType(), t.span)
                fallbackTree
            else: t

        #[ -------------- XML ---------------------------------------------------- ]#

        open lazy val xmlp: xml.MarkupParsers.MarkupParser =
            """ The markup parser.
                The first time this lazy val is accessed, we assume we were trying to parse an XML literal.
                The current position is recorded for later error reporting if it turns out
                that we don't have scala-xml on the compilation classpath.
            """
            myFirstXmlPos := source.atSpan(Span(`in`.offset))
            new MarkupParser(self, True)

        open def firstXmlPos: SourcePosition = myFirstXmlPos
        """ The position of the first XML literal encountered while parsing,
            NoSourcePosition if there were no XML literals.
        """

        private var myFirstXmlPos: SourcePosition := NoSourcePosition
        object symbXMLBuilder extends xml.SymbolicXMLBuilder(self, True)  # DEBUG choices
        open def xmlLiteral(): Tree = xmlDeprecationWarning(xmlp.xLiteral)
        open def xmlLiteralPattern(): Tree = xmlDeprecationWarning(xmlp.xLiteralPattern)

        private def xmlDeprecationWarning(tree: Tree): Tree =
            report.errorOrMigrationWarning(
                em"XML literals are no longer supported.\n             |See https://docs.scala-lang.org/scala3/reference/dropped-features/xml.html",
                tree.srcPos,
                MigrationVersion.XmlLiteral
            )
            tree

        #[ -------- COMBINATORS -------------------------------------------------------- ]#

        open def enclosed[T](tok: Token, body: => T): T =
            accept(tok)
            try: body
            finally: accept(tok + 1)

        open def enclosedWithCommas[T](tok: Token, body: => T): T =
            """ Same as enclosed, but if closing token is missing, add `,` to the expected tokens
                in the error message provided the next token could have followed a `,`.
            """
            accept(tok)
            closing = tok + 1
            isEmpty = `in`.token == closing
            ts = body
            if `in`.token != closing:
                followComma = if tok == LPAREN: canStartExprTokens3 else: canStartTypeTokens
                prefix = if not isEmpty and followComma.contains(`in`.token): "',' or " else: ""
                syntaxErrorOrIncomplete(ExpectedTokenButFound(closing, `in`.token, prefix))
            if `in`.token == closing: `in`.nextToken()
            ts

        open def inParens[T](body: => T): T = enclosed(LPAREN, body)
        open def inBraces[T](body: => T): T = enclosed(LBRACE, body)
        open def inBrackets[T](body: => T): T = enclosed(LBRACKET, body)
        open def inParensWithCommas[T](body: => T): T = enclosedWithCommas(LPAREN, body)
        open def inBracketsWithCommas[T](body: => T): T = enclosedWithCommas(LBRACKET, body)

        open def inBracesOrIndented[T](body: => T, rewriteWithColon: Boolean = False): T =
            if `in`.token == INDENT:
                rewriteToBraces = `in`.rewriteNoIndent and not testChars(`in`.lastOffset - 3, " =>")  # braces are always optional after `=>` so none should be inserted
                if rewriteToBraces: indentedToBraces(body) else: enclosed(INDENT, body)
            else if `in`.rewriteToIndent: bracesToIndented(body, rewriteWithColon)
            else: inBraces(body)

        open def inDefScopeBraces[T](body: => T, rewriteWithColon: Boolean = False): T =
            inBracesOrIndented(body, rewriteWithColon)

        open def commaSeparated[T](part: () => T): List[T] =
            """ <part> {`,` <part>}"""
            `in`.currentRegion.withCommasExpected(commaSeparatedRest(part(), part))

        open def commaSeparatedRest[T](leading: T, part: () => T): List[T] =
            """ {`,` <part>}

                currentRegion.commasExpected has to be set separately.
            """
            if `in`.token == COMMA:
                ts = new ListBuffer[T] += leading
                while `in`.token == COMMA:
                    `in`.nextToken()
                    ts += part()
                ts.toList
            else: leading :: Nil

        open def maybeNamed(op: () => Tree): () => Tree =
            () =>
                if isIdent and `in`.lookahead.token == EQUALS and sourceVersion.enablesNamedTuples:
                    atSpan(`in`.offset):
                        name = ident()
                        `in`.nextToken()
                        NamedArg(name, op())
                else: op()

        open def inSepRegion[T](f: Region => Region)(op: => T): T =
            cur = `in`.currentRegion
            `in`.currentRegion := f(cur)
            try: op
            finally: `in`.currentRegion := cur

        open def subPart[T](body: () => T): T =
            """ Parse `body` while checking (under -no-indent) that a `{` is not missing before it.
                This is done as follows:
                  If the next token S is indented relative to the current region,
                  and the end of `body` is followed by a new line and another statement,
                  check that that other statement is indented less than S
            """
            match `in`.currentRegion:
            case (r: InBraces) if `in`.isAfterLineEnd:
                startIndentWidth = `in`.indentWidth(`in`.offset)
                if r.indentWidth < startIndentWidth:
                    # Note: we can get here only if indentation is not significant
                    # If indentation is significant, we would see an <indent> as current token
                    # and the indent region would be Indented instead of InBraces.
                    #
                    # If indentation would be significant, an <indent> would be inserted here.
                    t = body()
                    # Therefore, make sure there would be a matching <outdent>
                    def nextIndentWidth = `in`.indentWidth(`in`.next.offset)
                    if `in`.isNewLine and not (nextIndentWidth < startIndentWidth):
                        warning(
                            if startIndentWidth <= nextIndentWidth: IndentationWarning(missing = LBRACE, before = t.tryToShow) else: `in`.spaceTabMismatchMsg(startIndentWidth, nextIndentWidth),
                            `in`.next.offset
                        )
                    t
                else: body()
            case _: body()

        open def checkNextNotIndented(): Unit =
            """ Check that this is not the start of a statement that's indented relative to the current region."""
            if `in`.isNewLine:
                nextIndentWidth = `in`.indentWidth(`in`.next.offset)
                if `in`.currentRegion.indentWidth < nextIndentWidth and `in`.currentRegion.closedBy == OUTDENT:
                    warning(IndentationWarning(missing = *Seq(LBRACE, COLONop)), `in`.next.offset)

        #[ -------- REWRITES ----------------------------------------------------------- ]#

        var possibleColonOffset: Int := -1
        """ The last offset where a colon at the end of line would be required if a subsequent { ... }
            block would be converted to an indentation region.
        """

        open def testChar(idx: Int, p: Char => Boolean): Boolean =
            txt = source.textContent()
            idx >= 0 and idx < txt.length and p(txt(idx))

        open def testChar(idx: Int, c: Char): Boolean =
            txt = source.textContent()
            idx >= 0 and idx < txt.length and txt(idx) == c

        open def testChars(`from`: Int, str: String): Boolean =
            str.isEmpty or testChar(`from`, str.head) and testChars(`from` + 1, str.tail)

        open def skipBlanks(idx: Int, step: Int = 1): Int =
            if (testChar(idx, c => c == c' ' or c == c'\t' or c == Chars.CR)): skipBlanks(idx + step, step)
            else: idx

        open def indentedToBraces[T](body: => T): T =
            """ Parse indentation region `body` and rewrite it to be in braces instead"""
            enclRegion = `in`.currentRegion.enclosing  # capture on entry
            def indentWidth = enclRegion.indentWidth
            followsColon = testChar(`in`.lastOffset - 1, c':')

            def isPartialIf(expr: Tree): Boolean =
                """ Is `expr` a tree that lacks a final `else`? Put such trees in `{...}` to make
                    sure we don't accidentally merge them with a following `else`.
                """
                match expr:
                case If(_, _, EmptyTree): True
                case If(_, _, e): isPartialIf(e)
                case _: False

            def isBlockFunction[T](expr: T): Boolean =
                """ Is `expr` a (possibly curried) function that has a multi-statement block
                    as body? Put such trees in `{...}` since we don't enclose statements following
                    a `=>` in braces.
                """
                match expr:
                case Function(_, body): isBlockFunction(body)
                case Block(stats, expr): stats.nonEmpty or isBlockFunction(expr)
                case _: False

            def closingOffset(lineStart: Offset): Offset =
                """ Start of first line after in.lastOffset that does not have a comment
                    at indent width greater than the indent width of the closing brace.
                """
                if `in`.lineOffset >= 0 and lineStart >= `in`.lineOffset: `in`.lineOffset
                else:
                    commentStart = skipBlanks(lineStart)
                    if testChar(commentStart, c'/') and indentWidth < `in`.indentWidth(commentStart):
                        closingOffset(source.nextLine(lineStart))
                    else: lineStart

            def needsBraces(t: Any): Boolean =
                match t:
                case Match(EmptyTree, _): True
                case Block(stats, expr): stats.nonEmpty or needsBraces(expr)
                case (expr: Tree): followsColon or isPartialIf(expr) and `in`.token == ELSE or isBlockFunction(expr)
                case _: True

            # begin indentedToBraces
            startOpening =
                if followsColon:
                    if testChar(`in`.lastOffset - 2, c' '): `in`.lastOffset - 2 else: `in`.lastOffset - 1
                else: `in`.lastOffset

            endOpening = `in`.lastOffset
            t = enclosed(INDENT, body)
            if needsBraces(t):
                patch(source, Span(startOpening, endOpening), " {")
                next = `in`.next

                def closedByEndMarker =
                    next.token == END and (next.offset - next.lineOffset) == indentWidth.toPrefixSize

                if closedByEndMarker: patch(source, Span(next.offset), "} // ")
                else:
                    patch(source, Span(closingOffset(source.nextLine(`in`.lastOffset))), indentWidth.toPrefix + "}\n")
            t
        end indentedToBraces

        open def startingElimRegion(colonRequired: Boolean): (Offset, Offset) =
            """ The region to eliminate when replacing an opening `(` or `{` that ends a line.
                The `(` or `{` is at in.offset.
            """
            skipped = skipBlanks(`in`.offset + 1)
            if (`in`.isAfterLineEnd):  # skip the whole line
                if (testChar(skipped, Chars.LF) and not colonRequired): (`in`.lineOffset, skipped + 1)
                else: (`in`.offset, skipped)
            else if (testChar(`in`.offset - 1, c' ')): (`in`.offset - 1, `in`.offset + 1)
            else: (`in`.offset, `in`.offset + 1)

        open def closingElimRegion(): (Offset, Offset) =
            """ The region to eliminate when replacing a closing `)` or `}` that starts a new line
                The `)` or `}` precedes in.lastOffset.
            """
            skipped = skipBlanks(`in`.lastOffset)
            if (testChar(skipped, Chars.LF)): #[ if `)` or `}` is on a line by itself ]# (source.startOfLine(`in`.lastOffset), skipped + 1)  #   skip the whole line
            else: #[ else ]# (`in`.lastOffset - 1, skipped)
            #   move the following text up to where the `)` or `}` was

        private var inMigratedDoWhile := False
        """ Inside a `do`/`while` that is rewritten to `while ({ ... }) ()`, whose braces must stay"""

        open def bracesToIndented[T](body: => T, rewriteWithColon: Boolean): T =
            " Parse brace-enclosed `body` and rewrite it to be an indentation region instead, if possible.\n If possible means:\n  1. not inside (...), [...], case ... =>\n  2. opening brace `{` is at end of line\n  3. closing brace `}` is at start of line\n  4. there is at least one token between the braces\n  5. the closing brace is also at the end of the line, or it is followed by one of\n     `then`, `else`, `do`, `catch`, `finally`, `yield`, or `match`.\n  6. the opening brace does not follow a `=>`. The reason for this condition is that\n     rewriting back to braces does not work after `=>` (since in most cases braces are omitted\n     after a `=>` it would be annoying if braces were inserted).\n  7. not a code block being the input to a direct symbolic function call `inst method {\\n expr \\n}` cannot\n     become `inst method :\\n expr` for a fully symbolic method"
            underColonSyntax = possibleColonOffset == `in`.lastOffset
            colonRequired = rewriteWithColon or underColonSyntax
            val (startOpening, endOpening) = startingElimRegion(colonRequired)
            isOutermost = `in`.currentRegion.isOutermost

            def allBraces(r: Region): Boolean =
                match r:
                case (r: Indented): r.isOutermost or allBraces(r.enclosing)
                case (r: InBraces): allBraces(r.enclosing)
                case _: False

            var canRewrite :=
                not inMigratedDoWhile and #[ its braces end up in `while ({ ... }) ()` ]# allBraces(`in`.currentRegion)
                and #[ test (1) ]# not testChars(`in`.lastOffset - 3, " =>")
            # test(6)

            def isStartOfSymbolicFunction: Boolean =
                opStack.headOption.exists: x =>
                    bq = x.operator.isBackquoted
                    op = x.operator.name.toSimpleName.decode.forall(Chars.isOperatorPart)
                    loc = startOpening < x.offset and x.offset < endOpening
                    res = not bq and op and loc
                    res

            t =
                enclosed(LBRACE, local:
                    canRewrite &= `in`.isAfterLineEnd  # test (2)
                    curOffset = `in`.offset
                    try:
                        bodyResolved = body
                        match bodyResolved:
                        case (x: (Match | Block)): canRewrite &= not isStartOfSymbolicFunction  # test (7)
                        case _: ()
                        bodyResolved
                    finally: canRewrite &= `in`.isAfterLineEnd and `in`.offset != curOffset
                    # test (3)(4)
                )

            canRewrite &= `in`.isAfterLineEnd or statCtdTokens.contains(`in`.token)  # test (5)
            if canRewrite and (not underColonSyntax or sourceVersion.enablesFewerBraces):
                openingPatchStr =
                    if not colonRequired: ""
                    else if testChar(startOpening - 1, Chars.isOperatorPart(_)): " :"
                    else: ":"

                val (startClosing, endClosing) = closingElimRegion()
                patch(source, Span(startOpening, endOpening), openingPatchStr)
                patch(source, Span(startClosing, endClosing), "")
            t

        open def dropParensOrBraces(start: Offset, endStr: String): Unit =
            """ Drop (...) or { ... }, replacing the closing element with `endStr`"""
            if (testChar(start + 1, Chars.isLineBreakChar)):
                patch(source, Span(if (testChar(start - 1, c' ')): start - 1 else: start, start + 1), "")
            else:
                patch(
                    source,
                    Span(start, start + 1),
                    if (testChar(start - 1, Chars.isIdentifierPart)): " " else: ""
                )
            closingStartsLine = testChar(skipBlanks(`in`.lastOffset - 2, -1), Chars.LF)
            preFill = if (closingStartsLine or endStr.isEmpty): "" else: " "
            postFill = if (`in`.lastOffset == `in`.offset): " " else: ""
            val (startClosing, endClosing) =
                if (closingStartsLine and endStr.isEmpty): closingElimRegion()
                else: (`in`.lastOffset - 1, `in`.lastOffset)
            patch(source, Span(startClosing, endClosing), s"{preFill}{endStr}{postFill}")

        open def widenIfWholeLine(span: Span): Span =
            """ If all other characters on the same line as `span` are blanks, widen to
                the whole line.
            """
            start = skipBlanks(span.start - 1, -1)
            end = skipBlanks(span.end, 1)
            if (testChar(start, Chars.LF) and testChar(end, Chars.LF)): Span(start, end) else: span

        open def dropTerminator(): Unit =
            """ Drop current token, if it is a `then` or `do`."""
            if `in`.token == THEN or `in`.token == DO:
                var startOffset := `in`.offset
                var endOffset := `in`.lastCharOffset
                if (`in`.isAfterLineEnd):
                    if (testChar(endOffset, c' ')): endOffset += 1
                else if (testChar(startOffset - 1, c' ') and not overlapsPatch(source, Span(startOffset - 1, endOffset))):
                    startOffset -= 1
                patch(source, widenIfWholeLine(Span(startOffset, endOffset)), "")

        open def revertToParens(t: Tree): Unit =
            """ rewrite code with (...) around the source code of `t`"""
            if (t.span.exists):
                patch(source, t.span.startPos, "(")
                patch(source, t.span.endPos, ")")
                dropTerminator()

        #[ --------- LOOKAHEAD --------------------------------------- ]#

        open def followedByToken(query: Token): Boolean =
            """ In the tokens following the current one, does `query` precede any of the tokens that
                 - must start a statement, or
                 - separate two statements, or
                 - continue a statement (e.g. `else`, catch`), or
                 - terminate the current scope?
            """
            lookahead = `in`.LookaheadScanner()
            var braces := 0
            while (True):
                token = lookahead.token
                if (query != LARROW and token == XMLSTART): return False
                if (braces == 0):
                    if (token == query): return True
                    if (stopScanTokens.contains(token) or lookahead.isNestedEnd): return False
                else if (token == EOF): return False
                else if (lookahead.isNestedEnd): braces -= 1
                if (lookahead.isNestedStart): braces += 1
                lookahead.nextToken()
            False

        open def followingIsEnclosedGenerators(): Boolean =
            """ Is the following sequence the generators of a for-expression enclosed in (...)?"""
            lookahead = `in`.LookaheadScanner()
            var parens := 1
            lookahead.nextToken()
            while (parens != 0 and lookahead.token != EOF):
                token = lookahead.token
                if (token == XMLSTART): return True
                if (token == LPAREN): parens += 1
                else if (token == RPAREN): parens -= 1
                lookahead.nextToken()
            if (lookahead.token == LARROW): False  # it's a pattern  # it's not a pattern since token cannot be an infix operator
            else if (lookahead.isIdent): True
            else: followedByToken(LARROW)
            # `<-` comes before possible statement starts

        open def followingIsGivenDefWithColon() =
            """ Are the next tokens a valid continuation of a named given def?
                i.e. an identifier, possibly followed by type and value parameters, followed by `:`?
                @pre  The current token is an identifier
            """
            lookahead = `in`.LookaheadScanner()
            if lookahead.isIdent: lookahead.nextToken()

            def skipParams(): Unit =
                if lookahead.token == LPAREN or lookahead.token == LBRACKET:
                    lookahead.skipParens()
                    skipParams()
                else if lookahead.isNewLine:
                    lookahead.nextToken()
                    skipParams()

            skipParams()
            lookahead.isColon and:  # in the new given syntax, a `:` at EOL after an identifier represents a single identifier given
                not sourceVersion.enablesNewGivens or:
                    # Example:
                    #    given C:
                    #      def f = ...
                    lookahead.nextToken()
                    not lookahead.isAfterLineEnd
                or lookahead.isIdent and:
                    # Support for for pre-3.6 syntax where type is put on the next line
                    # Examples:
                    #     given namedGiven:
                    #       X[T] with {}
                    #     given otherGiven:
                    #       X[T] = new X[T]{}

                    lookahead.nextToken()
                    skipParams()
                    lookahead.token == WITH or lookahead.token == EQUALS

        open def followingIsArrow() =
            lookahead = `in`.LookaheadScanner()
            lookahead.skipParens()
            lookahead.token == ARROW

        open def followingIsExtension() =
            next = `in`.lookahead.token
            next == LBRACKET or next == LPAREN

        open def followingIsSelfType() =
            lookahead = `in`.LookaheadScanner(allowIndent = True)
            lookahead.nextToken()
            lookahead.token == COLONfollow and:
                lookahead.observeColonEOL(inTemplate = False)
                lookahead.nextToken()
                canStartInfixTypeTokens.contains(lookahead.token)

        open def followingIsVararg(): Boolean =
            """ Is current ident a `*`, and is it followed by a `)`, `, )`, `,EOF`? The latter two are not
               syntactically valid, but we need to include them here for error recovery.
               Under experimental.multiSpreads we allow `*`` followed by `,` unconditionally.
            """
            `in`.isIdent(nme.raw.STAR) and:
                lookahead = `in`.LookaheadScanner()
                lookahead.nextToken()
                lookahead.token == RPAREN or lookahead.token == COMMA and:
                    `in`.featureEnabled(Feature.multiSpreads) or:
                        lookahead.nextToken()
                        lookahead.token == RPAREN or lookahead.token == EOF

        open def followingIsLambdaParams() =
            """ When encountering a `:`, is that in the binding of a lambda?
                @pre location of the enclosing expression is `InParens`, so there is an open `(`.
            """
            lookahead = `in`.LookaheadScanner()
            lookahead.nextToken()
            while lookahead.token != RPAREN and lookahead.token != EOF:
                if lookahead.token == LPAREN: lookahead.skipParens() else: lookahead.nextToken()
            lookahead.token == RPAREN and:
                lookahead.nextToken()
                lookahead.isArrow

        open def followingIsLambdaAfterColon(): Option[() => Tree] =
            """ Is the token sequence following the current `:` token classified as a lambda?
                If yes return a defined parsing function to parse the lambda body, if not
                return None. The case is triggered in two situations:
                 1. If the input starts with an identifier, a wildcard, or something
                    enclosed in (...) or [...], this is followed by a `=>` or `?=>`,
                    and one of the following two subcases applies:
                   1a. The next token is an indent. In this case the return parsing function parses
                       an Expr in location Location.InColonArg.
                   1b. The next token is on the same line and the enclosing region is not `(...)`.
                       In this case the parsing function parses an Expr in location Location.InColonArg
                       enclosed in a SingleLineLambda region, and then eats the ENDlambda token
                       generated by the Scanner at the end of that region.
                   The reason for excluding (1b) in regions enclosed in parentheses is to avoid
                   an ambiguity with type ascription `(x: A => B)`, where function types are only
                   allowed inside parentheses.
                 2. The input starts with a `case`.
            """
            lookahead =
                `in`.LookaheadScanner(allowIndent = True).tap:
                    _.currentRegion.knownWidth := `in`.currentRegion.indentWidth

            def isArrowIndent(): Option[() => Tree] =
                if lookahead.isArrow:
                    lookahead.observeArrowIndented()
                    if lookahead.token == INDENT or lookahead.token == EOF: Some(() => expr(Location.InColonArg))
                    else if Feature.isPreviewEnabled or `in`.featureEnabled(Feature.relaxedLambdaSyntax):
                        match isParamsAndArrow():
                        case Some(_) as success: success
                        case _ if not `in`.currentRegion.isInstanceOf[InParens]:
                            if `in`.currentRegion.isInstanceOf[SingleLineLambda]:
                                syntaxError:
                                    em"Can't have two single line lambdas on the same line, enclose the second in parentheses"
                            Some: () =>
                                t = inSepRegion(SingleLineLambda(_))(expr(Location.InColonArg))
                                accept(ENDlambda)
                                t
                        case _: `None`
                    else: `None`
                else: `None`

            def isParamsAndArrow(): Option[() => Tree] =
                lookahead.nextToken()
                if lookahead.isIdent or lookahead.token == USCORE:
                    lookahead.nextToken()
                    isArrowIndent()
                else if lookahead.token == LPAREN or lookahead.token == LBRACKET:
                    lookahead.skipParens()
                    isArrowIndent()
                else if lookahead.token == CASE and (Feature.isPreviewEnabled or `in`.featureEnabled(Feature.relaxedLambdaSyntax)):
                    Some(() => inSepRegion(SingleLineLambda(_))(singleCaseMatch()).tap(_ => accept(ENDlambda)))
                else: `None`

            isParamsAndArrow()
        end followingIsLambdaAfterColon

        open def nextCanFollowOperator(leadingOperandTokens: BitSet): Boolean =  # important for REPL completions
            """ Can the next lookahead token start an operand as defined by
                leadingOperandTokens, or is postfix ops enabled?
                This is used to decide whether the current token can be an infix operator.
            """
            leadingOperandTokens.contains(`in`.lookahead.token) or `in`.postfixOpsEnabled or `in`.lookahead.token == COLONop or `in`.lookahead.token == EOF
            or ctx.mode.`is`(Mode.Interactive)
        # in interactive mode the next tokens might be missing

        #[ --------- OPERAND/OPERATOR STACK --------------------------------------- ]#

        var opStack: List[OpInfo] := Nil

        open def checkAssoc(offset: Token, op1: Name, op2: Name | Null, op2LeftAssoc: Boolean): Unit =
            if (op1.isRightAssocOperatorName == op2LeftAssoc):
                syntaxError(MixedLeftAndRightAssociativeOps(op1, op2, op2LeftAssoc), offset)

        open def reduceStack(base: List[OpInfo], top: Tree, prec: Int, leftAssoc: Boolean, op2: Name | Null, isType: Boolean): Tree =
            if (opStack != base and precedence(opStack.head.operator.name) == prec):
                checkAssoc(opStack.head.offset, opStack.head.operator.name, op2, leftAssoc)

            def recur(top: Tree): Tree =
                if (opStack == base): top
                else:
                    opInfo = opStack.head
                    opPrec = precedence(opInfo.operator.name)
                    if (prec < opPrec or leftAssoc and prec == opPrec):
                        opStack := opStack.tail
                        recur:
                            migrateInfixOp(opInfo, isType):
                                atSpan(opInfo.operator.span `union` opInfo.operand.span `union` top.span):
                                    InfixOp(opInfo.operand, opInfo.operator, top)
                    else: top

            recur(top)

        private def migrateInfixOp(opInfo: OpInfo, isType: Boolean)(infixOp: InfixOp): Tree =
            def isNamedTupleOperator =
                match opInfo.operator.name:
                case nme.EQ | nme.NE | nme.eq | nme.ne | nme.++ | nme.zip | nme.PUREARROW: True
                case _: False

            def handle(args: List[Tree]): Tree =
                from .MigrationVersion import AmbiguousNamedTupleSyntax as ANTS
                report.errorOrMigrationWarning(DeprecatedInfixNamedArgumentSyntax(), infixOp.right.srcPos, ANTS)
                if ANTS.needsPatch:
                    asApply = cpy.Apply(infixOp)(Select(opInfo.operand, opInfo.operator.name), args)
                    patch(source, infixOp.span, asApply.show(using ctx.withoutColors))
                    asApply  # allow to use pre-3.6 syntax in migration mode
                else: infixOp

            if isType: infixOp
            else:
                match infixOp.right:
                case Tuple(args) if args.exists(_.isInstanceOf[NamedArg]) and not isNamedTupleOperator: handle(args)
                case Parens(Assign(ident, value) as assign) if not isNamedTupleOperator: handle(assign :: Nil)
                case _: infixOp

        open def detectColonLambda: Option[() => Tree] =
            """ Optionally, if we are seeing a lambda argument after a colon of the form
                  : (params) =>
                    body
                or a single-line lambda
                  : (params) => body
                or a case clause
                  : case pat guard => rhs
                then return the function used to parse `body` or the case clause.
            """
            if sourceVersion.enablesFewerBraces and `in`.token == COLONfollow: followingIsLambdaAfterColon()
            else: `None`

        open def infixOps(first: Tree, canStartOperand: Token => Boolean, operand: Location => Tree, location: Location, kind: ParseKind, isOperator: => Boolean): Tree =
            """   operand { infixop operand | MatchClause } [postfixop],

                respecting rules of associativity and precedence.
                @param isOperator    the current token counts as an operator.
                @param maybePostfix  postfix operators are allowed.
            """
            base = opStack

            def recur(top: Tree): Tree =
                def isType = kind == ParseKind.Type
                def maybePostfix = kind == ParseKind.Expr and `in`.postfixOpsEnabled
                if isIdent and isOperator:
                    op = if isType: typeIdent() else: termIdent()

                    top1 =
                        reduceStack(base, top, precedence(op.name), not op.name.isRightAssocOperatorName, op.name, isType)

                    opStack := OpInfo(top1, op, `in`.offset) :: opStack
                    colonAtEOLOpt()
                    newLineOptWhenFollowing(canStartOperand)
                    match detectColonLambda:
                    case Some(parseExpr):
                        `in`.nextToken()
                        recur(parseExpr())
                    case _:
                        if maybePostfix and not canStartOperand(`in`.token):
                            topInfo = opStack.head
                            opStack := opStack.tail
                            od = reduceStack(base, topInfo.operand, 0, True, `in`.name, isType)
                            atSpan(startOffset(od), topInfo.offset)(PostfixOp(od, topInfo.operator))
                        else: recur(operand(location))
                else:
                    t = reduceStack(base, top, minPrec, leftAssoc = True, `in`.name, isType)
                    if not isType and `in`.token == MATCH: recurAtMinPrec(matchClause(t)) else: t

            def recurAtMinPrec(top: Tree): Tree =
                if isIdent and isOperator and precedence(`in`.name.nn) == minInfixPrec or `in`.token == MATCH:
                    recur(top)
                else: top

            res = recur(first)
            if isIdent(nme.raw.STAR) and not followingIsVararg():
                syntaxError(em"spread operator `*` not allowed here; must come last in a parameter list")
                `in`.nextToken()
            res
        end infixOps

        #[ -------- IDENTIFIERS AND LITERALS ------------------------------------------- ]#

        open def ident(): TermName =
            """ Accept identifier and return its name as a term name."""
            if (isIdent):
                name = `in`.name.nn
                if name == nme.CONSTRUCTOR or name == nme.STATIC_CONSTRUCTOR:
                    report.error(IllegalIdentifier(name), `in`.sourcePos())
                `in`.nextToken()
                name
            else:
                syntaxErrorOrIncomplete(ExpectedTokenButFound(IDENTIFIER, `in`.token))
                nme.ERROR

        extension (nameTree: NameTree):
            inline def checkPatternName: {nameTree} =
                if not isBackquoted(nameTree) and nameTree.name.toSimpleName.contains(c'$'):
                    report.errorOrMigrationWarning(
                        IllegalIdentifier(nameTree.name),
                        nameTree.srcPos,
                        MigrationVersion.IdentifierDollars
                    )
                nameTree

        open def termIdent(): Ident =
            """ Accept identifier and return Ident with its name as a term name."""
            makeIdent(`in`.token, `in`.offset, ident())

        open def typeIdent(): Ident =
            """ Accept identifier and return Ident with its name as a type name."""
            makeIdent(`in`.token, `in`.offset, ident().toTypeName)

        private def makeIdent(tok: Token, offset: Offset, name: Name) =
            tree = Ident(name)
            if (tok == BACKQUOTED_IDENT): tree.pushAttachment(Backquoted, ())
            # Make sure that even trees with parsing errors have an offset that is within the offset
            errorOffset = offset `min` (`in`.lastOffset - 1)
            if (tree.name == nme.ERROR and tree.span == NoSpan): tree.withSpan(Span(errorOffset, errorOffset))
            else: atSpan(offset)(tree)

        open def wildcardIdent(): Ident = atSpan(accept(USCORE))(Ident(nme.WILDCARD))

        open def selectorOrMatch(t: Tree): Tree =
            """ Accept identifier or match clause acting as a selector on given tree `t`"""
            atSpan(startOffset(t), `in`.offset)(if `in`.token == MATCH: matchClause(t) else: Select(t, ident()))

        open def selector(t: Tree): Tree = atSpan(startOffset(t), `in`.offset)(Select(t, ident()))

        open def dotSelectors(t: Tree): Tree =
            """ DotSelectors ::= { `.' id }"""
            if (`in`.token == DOT):
                `in`.nextToken()
                dotSelectors(selector(t))
            else: t

        private val id: Tree => Tree = x => x

        open def simpleRef(): Tree =
            """ SimpleRef  ::= id
                            |  [id ‘.’] ‘this’
                            |  [id ‘.’] ‘super’ [ClassQualifier] ‘.’ id
            """
            start = `in`.offset

            def handleThis(qual: Ident) =
                `in`.nextToken()
                atSpan(start)(This(qual))

            def handleSuper(qual: Ident) =
                `in`.nextToken()
                mix = mixinQualifierOpt()
                t = atSpan(start)(Super(This(qual), mix))
                accept(DOT)
                selector(t)

            if `in`.token == THIS: handleThis(EmptyTypeIdent)
            else if `in`.token == SUPER: handleSuper(EmptyTypeIdent)
            else if `in`.token != INTERPOLATIONID and `in`.lookahead.token == DOT:
                tok = `in`.token
                offset = `in`.offset
                name = ident()
                def qual = makeIdent(tok, offset, name.toTypeName)
                match `in`.lookahead.token:
                case THIS:
                    `in`.nextToken()
                    handleThis(qual)
                case SUPER:
                    `in`.nextToken()
                    handleSuper(qual)
                case _: makeIdent(tok, offset, name)
            else: termIdent()
        end simpleRef

        open def mixinQualifierOpt(): Ident =
            """ MixinQualifier ::= `[' id `]'"""
            if (`in`.token == LBRACKET): inBrackets(atSpan(`in`.offset)(typeIdent())) else: EmptyTypeIdent

        open def qualId(): Tree = dotSelectors(termIdent())
        """ QualId ::= id {`.' id}"""

        open def simpleLiteral(): Tree =
            """ SimpleLiteral     ::=  [‘-’] integerLiteral
                                    |  [‘-’] floatingPointLiteral
                                    |  booleanLiteral
                                    |  characterLiteral
                                    |  stringLiteral
            """
            if isIdent(nme.raw.MINUS): literal(start = `in`.skipToken(), inTypeOrSingleton = True)
            else: literal(inTypeOrSingleton = True)

        open def literal(start: Int = `in`.offset, inPattern: Boolean = False, inTypeOrSingleton: Boolean = False, inStringInterpolation: Boolean = False): Tree =
            """ Literal           ::=  SimpleLiteral
                                    |  interpolatedString
                                    |  symbolLiteral
                                    |  ‘null’

                @param start   The offset of a preceding `-' sign, if any.
                               If the literal is not negated, start == in.offset.
            """
            def literalOf(token: Token): Tree =
                isNegated = start < `in`.offset
                def digits0 = `in`.removeNumberSeparators(`in`.strVal.nn)
                def digits = if isNegated: "-" + digits0 else: digits0
                if not inTypeOrSingleton:
                    if isNegated and start < `in`.offset - 1:
                        warning(IllegalLiteral(), start)
                        patch(Span(start, `in`.offset + `in`.strVal.nn.length), "-" + `in`.strVal.nn.trim)

                    def num(kind: NumberKind): Tree =
                        d = digits
                        if d.isEmpty:
                            syntaxError(IllegalLiteral(), start)
                            Literal(Constant.fromValue(None))
                        else: Number(d, kind)

                    match token:
                    case INTLIT: return num(NumberKind.Whole(`in`.base))
                    case DECILIT: return num(NumberKind.Decimal)
                    case EXPOLIT: return num(NumberKind.Floating)
                    case _: ()
                from scala.util.FromDigits import *
                def lit[T](value: T)(using Constant.ValueToConstant[T]): Tree = Literal(Constant.fromValue(value))
                try:
                    match token:
                    case INTLIT: lit(intFromDigits(digits, `in`.base))
                    case LONGLIT: lit(longFromDigits(digits, `in`.base))
                    case FLOATLIT: lit(floatFromDigits(digits))
                    case DOUBLELIT | DECILIT | EXPOLIT: lit(doubleFromDigits(digits))
                    case CHARLIT: lit(`in`.strVal.nn.head)
                    case STRINGLIT if not inStringInterpolation:
                        var str := `in`.strVal.nn
                        if `in`.delimChar == c"'": str := trim(str, start + `in`.delimCount)
                        lit(str)
                    case STRINGLIT | STRINGPART: lit(`in`.strVal.nn)
                    case TRUE: lit(True)
                    case FALSE: lit(False)
                    case NULL: lit(None)
                    case _:
                        syntaxErrorOrIncomplete(IllegalLiteral())
                        lit(None)
                except FromDigitsException as ex:
                    syntaxErrorOrIncomplete(ex.getMessage.toMessage)
                    lit(None)

            if (inStringInterpolation):
                t =
                    match `in`.token:
                    case STRINGLIT | STRINGPART:
                        value = `in`.strVal.nn
                        atSpan(start, start, start + value.length)(Literal(Constant(value)))
                    case _:
                        syntaxErrorOrIncomplete(IllegalLiteral())
                        atSpan(start)(Literal(Constant(None)))

                `in`.nextToken()
                t
            else:
                atSpan(start):
                    if (`in`.token == QUOTEID):
                        inName = `in`.name.nn
                        if ((staged & StageKind.Spliced) != 0 and Chars.isIdentifierStart(inName(0))):
                            t =
                                atSpan(`in`.offset + 1):
                                    tok = `in`.toToken(inName)
                                    match tok:
                                    case TRUE | FALSE | NULL: literalOf(tok)
                                    case THIS: This(EmptyTypeIdent)
                                    case _: Ident(inName)

                            `in`.nextToken()
                            Quote(t, Nil)
                        else:
                            if not `in`.featureEnabled(Feature.symbolLiterals):
                                name = `in`.name  # capture name (not `in`) in the warning message closure
                                report.errorOrMigrationWarning(
                                    em"symbol literal '{name} is no longer supported,\n                    |use a string literal \"{name}\" or an application Symbol(\"{name}\") instead,\n                    |or enclose in braces '{{{name}}} if you want a quoted expression.\n                    |For now, you can also `import language.deprecated.symbolLiterals` to accept\n                    |the idiom, but this possibility might no longer be available in the future.",
                                    `in`.sourcePos(),
                                    MigrationVersion.Scala2to3
                                )
                                if MigrationVersion.Scala2to3.needsPatch:
                                    patch(source, Span(`in`.offset, `in`.offset + 1), "Symbol(\"")
                                    patch(source, Span(`in`.charOffset - 1), "\")")
                            atSpan(`in`.skipToken())(SymbolLit(`in`.strVal.nn))
                    else if `in`.token == INTERPOLATIONID: interpolatedString(inPattern)
                    else:
                        t = literalOf(`in`.token)
                        `in`.nextToken()
                        t

        private val interpolatorsFromAny =
            Set(nme.toString_, nme.hashCode_, nme.getClass_, nme.synchronized_, nme.eq, nme.ne)

        private def interpolatedString(inPattern: Boolean): Tree =
            atSpan(`in`.offset):
                segmentBuf = new ArrayBuffer[Tree]
                interpolator = `in`.name.nn
                startOffset = `in`.charOffset
                `in`.nextToken()

                def interpolationExpr() =
                    atSpan(`in`.offset):
                        if `in`.token == IDENTIFIER: termIdent()
                        else if `in`.token == USCORE and inPattern:
                            `in`.nextToken()
                            Ident(nme.WILDCARD)
                        else if `in`.token == THIS:
                            `in`.nextToken()
                            This(EmptyTypeIdent)
                        else if `in`.token == LBRACE: if inPattern: Block(Nil, inBraces(pattern())) else: expr()
                        else:
                            report.error(InterpolatedStringError(), source.atSpan(Span(`in`.offset)))
                            EmptyTree

                def nextSegment(literalOffset: Offset) =
                    segmentBuf += Thicket(
                        literal(literalOffset, inPattern = inPattern, inStringInterpolation = True),
                        interpolationExpr()
                    )

                var offsetCorrection := `in`.delimCount
                while `in`.token == STRINGPART:
                    nextSegment(`in`.offset + offsetCorrection)
                    offsetCorrection := 0
                if `in`.token == STRINGLIT:
                    dedentWidth = if `in`.delimChar == c"'": trim.lastIndent(`in`.strVal.nn) else: None
                    segmentBuf += literal(`in`.offset + offsetCorrection, inPattern = inPattern, inStringInterpolation = True)
                    if dedentWidth != None:
                        for i in 0 `until` segmentBuf.length:
                            segmentBuf(i) :=
                                trim(
                                    segmentBuf(i),
                                    dedentWidth,
                                    isFirst = i == 0,
                                    isLast = i == segmentBuf.length - 1,
                                    isSpec = interpolator == nme.SPEC
                                )
                if interpolatorsFromAny(interpolator):
                    report.warning(
                        UseOfAnyMethodAsInterpolator(interpolator),
                        source.atSpan(Span(startOffset, `in`.charOffset))
                    )
                InterpolatedString(interpolator, segmentBuf.toList)

        object trim:
            """ Trimming '''-enclosed strings"""
            private case class Cut(offset: Int, length: Int)

            private def shorten(cs: String, cuts: List[Cut]): String =
                totalCutSize = cuts.map(_.length).sum
                if totalCutSize > cs.length: ""  # happens for empty '''-enclosed literals since the \n is counted twice
                else:
                    target = new java.lang.StringBuilder(cs.length - totalCutSize)

                    def recur(cuts: List[Cut], fromIdx: Int, toIdx: Int): Unit =
                        match cuts:
                        case Nil: target.append(cs, fromIdx, cs.length)
                        case Cut(offset, length) :: cuts1:
                            len = offset - fromIdx
                            target.append(cs, fromIdx, offset)
                            recur(cuts1, offset + length, toIdx + len)

                    recur(cuts, 0, 0)
                    target.toString

            private def trimStart(cs: String, strOffset: Int): List[Cut] =
                " Trim the start of a '''-literal, up to and including the first \\n.\n This must be all whitespace."
                var i := 0
                while i < cs.length and isWhitespace(cs(i)): i += 1
                if i < cs.length and cs(i) == Chars.LF: Cut(0, i + 1) :: Nil
                else:
                    syntaxError(em"Dedented string literal must start with newline after opening quotes", strOffset + i)
                    Nil

            private def trimEnd(cs: String, strOffset: Int): List[Cut] =
                " Trim the end of a '''-literal, up to and including the last \\n.\n This must be all whitespace."
                var i := cs.length - 1
                while i >= 0 and isWhitespace(cs(i)): i -= 1
                if i >= 0 and cs(i) == Chars.LF: Cut(i, cs.length - i) :: Nil
                else:
                    syntaxError(
                        em"Last line of dedented string literal must contain only whitespace before closing delimiter",
                        strOffset + i
                    )
                    Nil

            private def trimLeft(cs: String, width: IndentWidth, strOffset: Int): List[Cut] =
                """ Trim the IndentWidth prefix from all starts of lines.
                    Error if a line does not start with at least IndentWidth.
                """
                def checkCut(cut: Cut): Boolean =
                    if cut.length < 0:
                        var i := cut.offset
                        while isWhitespace(cs(i)): i += 1
                        if cs(i) != Chars.LF:
                            #[ lines consisting only of whitespace are ignored ]# syntaxError(
                                em"Line in dedented string literal must be indented at least as much as the closing delimiter\n                    |This indent   : {`in`.indentWidth(i, cs)}\n                    |Closing indent: {width}",
                                strOffset + i
                            )
                    cut.length > 0

                (0 `until` cs.length).filter(i => cs(i) == Chars.LF).map(i => Cut(i + 1, width.advance(cs, i + 1))).filter(checkCut).toList

            def lastIndent(cs: String): IndentWidth =
                """ The indentation width of the last line in `cs` (i.e. what comes before the closing `'''`)."""
                `in`.indentWidth(cs.length, cs)

            private def trimAll(cs: String, width: IndentWidth, strOffset: Int, isFirst: Boolean, isLast: Boolean): String =
                startCuts = if isFirst: trimStart(cs, strOffset) else: Nil
                var leftCuts := trimLeft(cs, width, strOffset)
                if isLast: leftCuts := leftCuts.dropRight(1)  # last trimLeft overlaps with trimEnd
                endCuts = if isLast: trimEnd(cs, strOffset) else: Nil
                shorten(cs, startCuts ++ leftCuts ++ endCuts)

            def apply(str: String, strOffset: Int): String =
                """ Trim a non-interpolated '''-enclosed string `str`.
                    The string without leading quotes starts at `strOffset`.
                """
                trimAll(str, lastIndent(str), strOffset, isFirst = True, isLast = True)

            def apply(tree: Tree, width: IndentWidth, isFirst: Boolean, isLast: Boolean, isSpec: Boolean): Tree =
                """ Trim part of '''-enclosed interpolated string literal"""
                match tree:
                case Thicket(lit :: rest): Thicket(apply(lit, width, isFirst, isLast, isSpec) :: rest)
                case Literal(Constant(str: String)):
                    trimmed =
                        if isSpec:
                            if isFirst:
                                # just replace the leading "spec" with spaces, keeping positions unchanged
                                str.patch(0, "    ", 4)
                            else: str
                        else: trimAll(str, width, tree.span.start, isFirst, isLast)

                    cpy.Literal(tree)(Constant(trimmed))

        #[ ------------- NEW LINES ------------------------------------------------- ]#

        open def newLineOpt(): Unit = if (`in`.token == NEWLINE): `in`.nextToken()
        open def newLinesOpt(): Unit = if `in`.isNewLine: `in`.nextToken()

        open def newLineOptWhenFollowedBy(token: Int): Unit =
            # note: next is defined here because current == NEWLINE
            if (`in`.token == NEWLINE and `in`.next.token == token): `in`.nextToken()

        open def newLinesOptWhenFollowedBy(token: Int): Unit =
            if `in`.isNewLine and `in`.next.token == token: `in`.nextToken()

        open def newLinesOptWhenFollowedBy(name: Name): Unit =
            if `in`.isNewLine and `in`.next.token == IDENTIFIER and `in`.next.name.nn == name: `in`.nextToken()

        open def newLineOptWhenFollowing(p: Int => Boolean): Unit =
            # note: next is defined here because current == NEWLINE
            if (`in`.token == NEWLINE and p(`in`.next.token)): newLineOpt()

        open def acceptIndent() =
            if `in`.token != INDENT: syntaxErrorOrIncomplete(em"indented definitions expected, {`in`} found")

        open def colonAtEOLOpt(): Unit =
            possibleColonOffset := `in`.lastOffset
            `in`.observeColonEOL(inTemplate = False)
            if `in`.token == COLONeol:
                `in`.nextToken()
                acceptIndent()

        open def argumentStart(): Unit =
            colonAtEOLOpt()
            if migrateTo3 and `in`.token == NEWLINE and `in`.next.token == LBRACE:
                `in`.nextToken()
                if `in`.indentWidth(`in`.offset) == `in`.currentRegion.indentWidth:
                    report.errorOrMigrationWarning(
                        em"This opening brace will start a new statement in Scala 3.\n                |It needs to be indented to the right to keep being treated as\n                |an argument to the previous expression.{rewriteNotice()}",
                        `in`.sourcePos(),
                        MigrationVersion.Scala2to3
                    )
                    if MigrationVersion.Scala2to3.needsPatch: patch(source, Span(`in`.offset), "  ")

        inline transparent def possibleTemplateStart(inline isNew: Boolean = False) =
            inline if isNew: newTemplateStart() else: (newTemplateStart(): Unit)

        open def newTemplateStart(): Boolean =
            """ Return true on trivial end"""
            `in`.observeColonEOL(inTemplate = True)
            if `in`.token == COLONeol:
                if `in`.lookahead.token == END:
                    `in`.token := NEWLINE
                    True
                else:
                    `in`.nextToken()
                    if `in`.token != LBRACE: acceptIndent()
                    False
            else:
                newLineOptWhenFollowedBy(LBRACE)
                False

        open def checkEndMarker[T <: Tree](stats: ListBuffer[T]): Unit =
            def updateSpanOfLast(last: T): Unit =
                match last:
                case (last: WithEndMarker[t]): last.withEndMarker()
                case _: ()
                last.span := last.span.withEnd(`in`.lastCharOffset)

            def matches(stat: T): Boolean =
                match stat:
                case (stat: MemberDef) if not stat.name.isEmpty:
                    if stat.name == nme.CONSTRUCTOR: `in`.token == THIS
                    else: `in`.isIdent and `in`.name.nn == stat.name.toTermName
                case ExtMethods(_, _): `in`.token == IDENTIFIER and `in`.name.nn == nme.`extension`
                case PackageDef(pid: RefTree, _): `in`.isIdent and `in`.name.nn == pid.name
                case (stat: MemberDef) if stat.mods.`is`(Given): `in`.token == GIVEN
                case (_: PatDef): `in`.token == VAL
                case (_: If): `in`.token == IF
                case (_: WhileDo): `in`.token == WHILE
                case (_: ParsedTry): `in`.token == TRY
                case (_: Match): `in`.token == MATCH
                case (_: New): `in`.token == NEW
                case (_: (ForYield | ForDo)): `in`.token == FOR
                case (apply: Apply) if `in`.featureEnabled(Feature.methodBlockEndMarkers):
                    name = apply.srcName
                    not name.isEmpty and `in`.isIdent and `in`.name.nn == name.toTermName
                case _: False

            def endName = if `in`.token == IDENTIFIER: `in`.name.toString else: tokenString(`in`.token)

            def matchesAndSetEnd(last: T): Boolean =
                didMatch = matches(last)
                if didMatch: updateSpanOfLast(last)
                didMatch

            if `in`.token == END:
                start = `in`.skipToken()
                if stats.isEmpty or not matchesAndSetEnd(stats.last):
                    syntaxError(em"misaligned end marker", Span(start, `in`.lastCharOffset))
                `in`.token := IDENTIFIER  # Leaving it as the original token can confuse newline insertion
                `in`.nextToken()
        end checkEndMarker

        #[ ------------- TYPES ------------------------------------------------------ ]#

        open def toplevelTyp(inContextBound: Boolean = False): Tree =
            """ Same as [[typ]], but if this results in a wildcard it emits a syntax error and
                returns a tree for type `Any` instead.
            """
            rejectWildcardType(typ(inContextBound))

        private def getFunction(tree: Tree): Option[Function] =
            match tree:
            case Parens(tree1): getFunction(tree1)
            case Block(Nil, tree1): getFunction(tree1)
            case (t: Function): Some(t)
            case _: `None`

        open def captureRef(): Tree =
            """ CaptureRef    ::=  { SimpleRef `.` } SimpleRef [`*`] [OnlyFilter] {ExceptFilter} [`.` `rd`] -- under captureChecking
                OnlyFilter    ::=  `.` `only` `[` QualId `]`
                ExceptFilter  ::=  `.` `except` `[` QualId `]`
            """
            def reachOpt(ref: Tree): Tree =
                if `in`.isIdent(nme.raw.STAR):
                    report.error("Reach capability is no longer supported", `in`.sourcePos())
                    `in`.nextToken()
                ref

            def restrictedOpt(ref: Tree): Tree =
                if `in`.token == DOT and `in`.lookahead.isIdent(nme.only):
                    atSpan(startOffset(ref)):
                        `in`.nextToken()
                        `in`.nextToken()
                        Annotated(ref, makeOnlyAnnot(inBrackets(convertToTypeId(qualId()))))
                else: ref

            def exceptOpt(ref: Tree): Tree =
                if `in`.token == DOT and `in`.lookahead.isIdent(nme.`except`):
                    ref1 =
                        atSpan(startOffset(ref)):
                            `in`.nextToken()
                            `in`.nextToken()
                            Annotated(ref, makeExceptAnnot(inBrackets(convertToTypeId(qualId()))))

                    exceptOpt(ref1)
                else: ref

            def readOnlyOpt(ref: Tree): Tree =
                if `in`.token == DOT and `in`.lookahead.isIdent(nme.rd):
                    atSpan(startOffset(ref)):
                        `in`.nextToken()
                        `in`.nextToken()
                        Annotated(ref, makeReadOnlyAnnot())
                else: ref

            def recur(ref: Tree): Tree =
                ref1 = readOnlyOpt(exceptOpt(restrictedOpt(reachOpt(ref))))
                if (ref1 `eq` ref) and `in`.token == DOT:
                    `in`.nextToken()
                    recur(selector(ref))
                else: ref1

            recur(simpleRef())
        end captureRef

        open def captureSet(): List[Tree] =
            """  CaptureSet ::=  `{` CaptureRef {`,` CaptureRef} `}`    -- under captureChecking"""
            inBraces(if `in`.token == RBRACE: Nil else: commaSeparated(captureRef))

        open def capturesAndResult(core: () => Tree): Tree =
            if Feature.ccEnabled and `in`.token == LBRACE and canStartCaptureSetContentsTokens.contains(`in`.lookahead.token):
                CapturesAndResult(captureSet(), core())
            else: core()

        open def typ(inContextBound: Boolean = False): Tree =
            """ Type           ::=  FunType
                                 |  TypTypeParamClause ‘=>>’ Type
                                 |  FunParamClause ‘=>>’ Type
                                 |  MatchType
                                 |  InfixType
                FunType        ::=  (MonoFunType | PolyFunType)
                MonoFunType    ::=  FunTypeArgs (‘=>’ | ‘?=>’) Type
                                 |  (‘->’ | ‘?->’ ) [CaptureSet] Type           -- under pureFunctions and captureChecking
                PolyFunType    ::=  TypTypeParamClause ‘=>’ Type
                                 |  TypTypeParamClause ‘->’ Type                -- under pureFunctions and captureChecking
                FunTypeArgs    ::=  InfixType
                                 |  `(' [ FunArgType {`,' FunArgType } ] `)'
                                 |  '(' [ TypedFunParam {',' TypedFunParam } ')'
                MatchType      ::=  InfixType `match` <<< TypeCaseClauses >>>
            """
            start = `in`.offset
            var funMods := Modifiers()

            def functionRest(params: List[Tree]): Tree =
                paramSpan = Span(start, `in`.lastOffset)
                atSpan(start, `in`.offset):
                    var token := `in`.token
                    var isPure := False
                    if isPureArrow(nme.PUREARROW):
                        isPure := True
                        token := ARROW
                    else if isPureArrow(nme.PURECTXARROW):
                        isPure := True
                        token := CTXARROW
                    else if token == TLARROW:
                        if not funMods.flags.isEmpty or params.isEmpty:
                            syntaxError(em"illegal parameter list for type lambda", start)
                            token := ARROW
                    else if Feature.pureFunsEnabled:
                        # `=>` means impure function under pureFunctions or captureChecking
                        # language imports, whereas `->` is then a regular function.
                        funMods |= Impure
                    if token == CTXARROW:
                        `in`.nextToken()
                        funMods |= Given
                    else if token == ARROW or token == TLARROW: `in`.nextToken()
                    else: accept(ARROW)
                    resultType = if isPure: capturesAndResult(() => typ()) else: typ()
                    if token == TLARROW:
                        for case ValDef(_, tpt, _) in params:
                            if isByNameType(tpt): syntaxError(em"parameter of type lambda may not be call-by-name", tpt.span)
                        TermLambdaTypeTree(params.asInstanceOf[List[ValDef]], resultType)
                    else if not funMods.flags.isEmpty:
                        if funMods.`is`(Given) and params.isEmpty:
                            funMods &~= Given
                            syntaxError(em"context function types require at least one parameter", paramSpan)
                        FunctionWithMods(params, resultType, funMods)
                    else if not ctx.settings.XkindProjector.isDefault:
                        val (newParams :+ newResultType, tparams) =
                            (replaceKindProjectorPlaceholders(params :+ resultType): @unchecked)
                        lambdaAbstract(tparams, Function(newParams, newResultType))
                    else: Function(params, resultType)

            def typeRest(t: Tree) =
                match `in`.token:
                case ARROW | CTXARROW: functionRest(t :: Nil)
                case MATCH: matchType(t)
                case FORSOME:
                    syntaxError(ExistentialTypesNoLongerSupported())
                    t
                case _ if isPureArrow: functionRest(t :: Nil)
                case _: t

            def convertToElem(t: Tree): Tree =
                match t:
                case ByNameTypeTree(t1):
                    syntaxError(ByNameParameterNotSupported(t), t.span)
                    t1
                case ValDef(name, tpt, _) as t:
                    if t.mods.`is`(Erased): report.error(ErasedTypesCanOnlyBeFunctionTypes(), t.srcPos)
                    NamedArg(name, convertToElem(tpt)).withSpan(t.span)
                case _: t

            if `in`.token == LPAREN:
                `in`.nextToken()
                if `in`.token == RPAREN:
                    `in`.nextToken()
                    functionRest(Nil)
                else:
                    paramStart = `in`.offset
                    def erasedMods(): Modifiers = if isErased: addModifier(EmptyModifiers) else: EmptyModifiers
                    leadingMods = erasedMods()

                    args =
                        `in`.currentRegion.withCommasExpected:
                            match funArgType():
                            case Ident(name) if name != tpnme.WILDCARD and `in`.isColon:
                                def funParam(start: Offset) =
                                    atSpan(start):
                                        mods = erasedMods()
                                        typedFunParam(`in`.offset, ident(), mods)

                                commaSeparatedRest(
                                    typedFunParam(paramStart, name.toTermName, leadingMods),
                                    () => funParam(`in`.offset)
                                )
                            case t:
                                if leadingMods.`is`(Erased):
                                    report.error(em"Erased function parameter must be named", leadingMods.mods.head.srcPos)
                                commaSeparatedRest(t, funArgType)

                    accept(RPAREN)
                    if `in`.isArrow or isPureArrow: functionRest(args)
                    else:
                        tuple = atSpan(start)(makeTupleOrParens(args.mapConserve(convertToElem)))
                        typeRest:
                            infixTypeRest(inContextBound)(refinedTypeRest(withTypeRest(annotTypeRest(simpleTypeRest(tuple)))))
            else if `in`.token == LBRACKET:
                start = `in`.offset
                tparams = typeParamClause(ParamOwner.Type)
                if `in`.token == TLARROW:
                    # Filter illegal context bounds and report syntax error
                    atSpan(start, `in`.skipToken()):
                        LambdaTypeTree(tparams.mapConserve(stripContextBounds("type lambdas")), toplevelTyp())
                else if `in`.token == ARROW or isPureArrow(nme.PUREARROW):
                    arrowOffset = `in`.skipToken()
                    body = toplevelTyp()
                    atSpan(start, arrowOffset)(PolyFunction(tparams, body))
                else:
                    accept(TLARROW)
                    typ()
            else if `in`.token == INDENT: enclosed(INDENT, typ())
            else: typeRest(infixType(inContextBound))
        end typ

        private def stripContextBounds(`in`: String)(tparam: TypeDef) =
            """ Removes context bounds from TypeDefs and returns a syntax error."""
            match tparam:
            case TypeDef(name, rhs: ContextBounds):
                syntaxError(em"context bounds are not allowed in {`in`}", rhs.span)
                TypeDef(name, rhs.bounds)
            case other: other

        private def makeKindProjectorTypeDef(name: TypeName): TypeDef =
            isVarianceAnnotated = name.startsWith("+") or name.startsWith("-")
            # We remove the variance marker from the name without passing along the specified variance at all
            # The real variance will be inferred at a later stage but may contradict the variance specified,
            # This is ok, because `-Xkind-projector` is for cross-compiling existing Scala 2 code, not for writing new code,
            # we may assume that variance annotations have already been checked by the Scala 2 compiler.
            unannotatedName = if (isVarianceAnnotated): name.mapLast(_.drop(1)) else: name
            TypeDef(unannotatedName, WildcardTypeBoundsTree()).withFlags(Param)

        private def replaceKindProjectorPlaceholders(params: List[Tree]): (List[Tree], List[TypeDef]) =
            """ Replaces kind-projector's `*` in a list of types arguments with synthetic names,
                returning the new argument list and the synthetic type definitions.
            """
            tparams = new ListBuffer[TypeDef]

            def addParam() =
                name = WildcardParamName.fresh().toTypeName
                tparams += makeKindProjectorTypeDef(name)
                Ident(name)

            uscores = ctx.settings.XkindProjector.value == "underscores"

            newParams =
                params.mapConserve:
                    case Ident(tpnme.raw.STAR | tpnme.raw.MINUS_STAR | tpnme.raw.PLUS_STAR) as param: addParam()
                    case Ident(tpnme.USCOREkw | tpnme.raw.MINUS_USCORE | tpnme.raw.PLUS_USCORE) as param if uscores:
                        addParam()
                    case other: other

            (newParams, tparams.toList)

        private def implicitKwPos(start: Int): Span =
            Span(start, start + nme.IMPLICITkw.asSimpleName.length)

        open def typedFunParam(start: Offset, name: TermName, mods: Modifiers = EmptyModifiers): ValDef =
            """ TypedFunParam   ::= [`erased`] id ':' Type"""
            atSpan(start):
                acceptColon()
                makeParameter(name, typ(), mods)

        open def funParamClause(): List[ValDef] =
            """  FunParamClause ::=  ‘(’ TypedFunParam {‘,’ TypedFunParam } ‘)’"""
            inParensWithCommas(commaSeparated(() => typedFunParam(`in`.offset, ident())))

        open def funParamClauses(): List[List[ValDef]] =
            if `in`.token == LPAREN: funParamClause() :: funParamClauses() else: Nil

        open def infixType(inContextBound: Boolean = False): Tree =
            infixTypeRest(inContextBound)(refinedType())
        """ InfixType ::= RefinedType {id [nl] RefinedType}
                       |  RefinedType `^`   -- under captureChecking
        """

        open def infixTypeRest(inContextBound: Boolean = False)(t: Tree, operand: Location => Tree = refinedTypeFn): Tree =
            infixOps(
                t,
                canStartInfixTypeTokens,
                operand,
                Location.Elsewhere,
                ParseKind.Type,
                isOperator = not followingIsVararg() and not isPureArrow and not (isIdent(nme.`as`) and sourceVersion.enablesNewGivens and inContextBound) and nextCanFollowOperator(canStartInfixTypeTokens)
            )

        open val refinedTypeFn: Location => Tree = _ => refinedType()
        """ RefinedType   ::=  WithType {[nl] Refinement} [`^` CaptureSet]"""

        open def refinedType(inPatternType: Boolean = False): Tree =
            refinedTypeRest(withType(inPatternType))

        private def isCaptureUpArrow =
            """ Disambiguation: a `^` is treated as a postfix operator meaning `^{any}`
                if followed by `{`, `->`, or `?->`,
                or followed by a new line (significant or not),
                or followed by a token that cannot start an infix type.
                Otherwise it is treated as an infix operator.
            """
            ahead = `in`.lookahead
            ahead.token == LBRACE or ahead.isIdent(nme.PUREARROW) or ahead.isIdent(nme.PURECTXARROW) or not canStartInfixTypeTokens.contains(ahead.token)
            or ahead.lineOffset > 0

        inline def gobbleHat(): Boolean =
            if Feature.ccEnabled and isIdent(nme.UPARROW):
                `in`.nextToken()
                True
            else: False

        open def refinedTypeRest(t: Tree): Tree =
            argumentStart()
            if `in`.isNestedStart:
                refinedTypeRest:
                    atSpan(startOffset(t))(RefinedTypeTree(rejectWildcardType(t), refinement(indentOK = True)))
            else if Feature.ccEnabled and `in`.isIdent(nme.UPARROW) and isCaptureUpArrow:
                atSpan(t.span.start):
                    `in`.nextToken()
                    if `in`.token == LBRACE: makeRetaining(t, captureSet(), tpnme.retains)
                    else: makeRetaining(t, Nil, tpnme.retainsCap)
            else: t

        open def withType(inPatternType: Boolean = False): Tree =
            """ WithType ::= AnnotType {`with' AnnotType}    (error since 3.10, deprecated since 3.4)

                `inPatternType` indicates that this type appears in a typed pattern
                position (such as `case x: A with B =>` or `case given A with B =>`).
                The pattern grammar here is `PatVar ':' RefinedType` (not `InfixType`),
                so `with` is accepted but `&` is not. When the `-rewrite` flag is also
                set, the textual `with -> &` patch on its own would therefore produce
                code that no longer parses; in that case we additionally wrap the whole
                rewritten `WithType` in parentheses, turning `A with B` into `(A & B)`.
            """
            withTypeRest(annotType(), inPatternType)

        open def withTypeRest(t: Tree, inPatternType: Boolean = False): Tree =
            if `in`.token == WITH:
                withOffset = `in`.offset
                `in`.nextToken()
                if `in`.token == LBRACE or `in`.token == INDENT: t
                else:
                    withSpan = Span(withOffset, withOffset + 4)
                    report.errorOrMigrationWarning(
                        DeprecatedWithOperator(rewriteNotice(`3.4-migration`)),
                        source.atSpan(withSpan),
                        MigrationVersion.WithOperator
                    )
                    if MigrationVersion.WithOperator.needsPatch: patch(source, withSpan, "&")
                    rest = withType()
                    if MigrationVersion.WithOperator.needsPatch and inPatternType:
                        patch(source, Span(t.span.start, t.span.start), "(")
                        patch(source, Span(rest.span.end, rest.span.end), ")")
                    atSpan(startOffset(t))(makeAndType(t, rest))
            else: t

        open def annotType(): Tree = annotTypeRest(simpleType())
        """ AnnotType ::= SimpleType {Annotation}"""

        open def annotType1(): Tree = annotTypeRest(simpleType1())
        """ AnnotType1 ::= SimpleType1 {Annotation}"""

        open def annotTypeRest(t: Tree): Tree =
            if (`in`.token == AT):
                annotTypeRest(atSpan(startOffset(t))(Annotated(rejectWildcardType(t), annot())))
            else: t

        open def typeBlock(): Tree =
            """ TypeBlock ::= {TypeBlockStat semi} Type"""
            match typeBlockStats():
            case Nil: typ()
            case tdefs: Block(tdefs, typ())

        open def typeBlockStats(): List[Tree] =
            tdefs = new ListBuffer[Tree]
            while `in`.token == TYPE: tdefs += typeBlockStat()
            tdefs.toList

        open def typeBlockStat(): Tree =
            """  TypeBlockStat ::= ‘type’ {nl} TypeDef"""
            mods = defAnnotsMods(BitSet())
            tdef = typeDefOrDcl(`in`.offset, `in`.skipToken(mods))
            `in`.observeOutdented()
            if `in`.token == SEMI: `in`.nextToken()
            if `in`.isNewLine: `in`.nextToken()
            tdef

        open def quote(inPattern: Boolean): Tree =
            """ Quoted ::=  ‘'’ ‘{’ Block ‘}’
                         |  ‘'’ ‘[’ TypeBlock ‘]’
            """
            atSpan(`in`.skipToken()):
                withinStaged(StageKind.Quoted | (if (inPattern): StageKind.QuotedPattern else: 0)):
                    body = if (`in`.token == LBRACKET): inBrackets(typeBlock()) else: inBraces(block(simplify = True))
                    Quote(body, Nil)

        open def splice(isType: Boolean): Tree =
            """ ExprSplice  ::=  ‘$’ spliceId          --     if inside quoted block
                              |  ‘$’ ‘{’ Block ‘}’     -- unless inside quoted pattern
                              |  ‘$’ ‘{’ Pattern ‘}’   --   when inside quoted pattern
                TypeSplice  ::=  ‘$’ spliceId          --    if inside quoted type
                              |  ‘$’ ‘{’ Block ‘}’     -- unless inside quoted type pattern
                              |  ‘$’ ‘{’ Pattern ‘}’   --   when inside quoted type pattern
            """
            start = `in`.offset
            atSpan(`in`.offset):
                inPattern = (staged & StageKind.QuotedPattern) != 0

                expr =
                    if (`in`.name.nn.length == 1):
                        `in`.nextToken()
                        inPattern = (staged & StageKind.QuotedPattern) != 0
                        withinStaged(StageKind.Spliced)(inBraces(if inPattern: pattern() else: block(simplify = True)))
                    else:
                        atSpan(`in`.offset + 1):
                            id = Ident(`in`.name.nn.drop(1))
                            `in`.nextToken()
                            id

                if isType:
                    msg = "Type splicing with `$` in quotes not supported anymore"
                    inPattern = (staged & StageKind.QuotedPattern) != 0

                    hint =
                        if inPattern: "Use lower cased variable name without the `$` instead"
                        else: "To use a given Type[T] in a quote just write T directly"

                    syntaxError(em"{msg}\n\nHint: {hint}", Span(start, `in`.lastOffset))
                    Ident(nme.ERROR.toTypeName)
                else if inPattern: SplicePattern(expr, Nil, Nil)
                else: Splice(expr)

        open def simpleType(): Tree =
            """  SimpleType      ::=  SimpleLiteral
                                   |  ‘?’ TypeBounds
                                   |  SimpleType1
                                   |  SimpleType ‘(’ Singletons ‘)’
                 Singletons      ::=  Singleton {‘,’ Singleton}
            """
            if isSimpleLiteral: SingletonTypeTree(simpleLiteral())
            else if `in`.token == USCORE:
                if ctx.settings.XkindProjector.value == "underscores" and not inMatchPattern:
                    start = `in`.skipToken()
                    Ident(tpnme.USCOREkw).withSpan(Span(start, `in`.lastOffset, start))
                else:
                    if not inMatchPattern:
                        report.errorOrMigrationWarning(
                            em"`_` is deprecated for wildcard arguments of types: use `?` instead{rewriteNotice(`3.4-migration`)}",
                            `in`.sourcePos(),
                            MigrationVersion.WildcardType
                        )
                    start = `in`.skipToken()
                    typeBounds().withSpan(Span(start, `in`.lastOffset, start)).tap: tbt =>
                        if not inMatchPattern and MigrationVersion.WildcardType.needsPatch:
                            offset_? = tbt.span.start
                            if Chars.isOperatorPart(source(offset_? + 1)):
                                patch(source, tbt.span, "?" + ctx.printer.toText(tbt).mkString())
                            else: patch(source, Span(offset_?, offset_? + 1), "?")
            else if (isIdent(nme.MINUS) or isIdent(nme.PLUS)) and `in`.lookahead.token == USCORE and ctx.settings.XkindProjector.value == "underscores":
                # Allow symbols -_ and +_ through for compatibility with code written using kind-projector in Scala 3 underscore mode.
                # While these signify variant type parameters in Scala 2 + kind-projector, we ignore their variance markers since variance is inferred.

                identName = `in`.name.nn.toTypeName ++ nme.USCOREkw
                start = `in`.skipToken()
                `in`.nextToken()
                Ident(identName).withSpan(Span(start, `in`.lastOffset, start))
            else if isIdent(nme.?):
                start = `in`.skipToken()
                typeBounds().withSpan(Span(start, `in`.lastOffset, start))
            else:
                tpt = simpleType1()
                if `in`.featureEnabled(Feature.modularity) and `in`.token == LPAREN: parArgumentExprss(wrapNew(tpt))
                else: tpt

        open def simpleType1() =
            """ SimpleType1      ::=  id
                                   |  Singleton `.' id
                                   |  Singleton `.' type
                                   |  ‘(’ ArgTypes ‘)’
                                   |  ‘(’ NamesAndTypes ‘)’
                                   |  Refinement
                                   |  TypeSplice                -- deprecated syntax (since 3.0.0)
                                   |  SimpleType1 TypeArgs
                                   |  SimpleType1 `#' id
            """
            simpleTypeRest:
                if `in`.token == LPAREN:
                    atSpan(`in`.offset):
                        makeTupleOrParens(inParensWithCommas(argTypes(namedOK = False, wildOK = True, tupleOK = True)))
                else if `in`.token == LBRACE:
                    atSpan(`in`.offset)(RefinedTypeTree(EmptyTree, refinement(indentOK = False)))
                else if (isSplice): splice(isType = True)
                else:
                    def singletonCompletion(t: Tree): Tree =
                        if `in`.token == DOT:
                            `in`.nextToken()
                            if `in`.token == TYPE:
                                `in`.nextToken()
                                atSpan(startOffset(t))(SingletonTypeTree(t))
                            else: singletonCompletion(selector(t))
                        else: convertToTypeId(t)

                    singletonCompletion(simpleRef())

        private def simpleTypeRest(t: Tree): Tree =
            match `in`.token:
            case HASH: simpleTypeRest(typeProjection(t))
            case LBRACKET:
                simpleTypeRest:
                    atSpan(startOffset(t)):
                        applied = rejectWildcardType(t)
                        args = typeArgs(namedOK = False, wildOK = True)
                        if (not ctx.settings.XkindProjector.isDefault):
                            def fail(): Tree =
                                syntaxError(
                                    em"λ requires a single argument of the form X => ... or (X, Y) => ...",
                                    Span(startOffset(t), `in`.lastOffset)
                                )
                                AppliedTypeTree(applied, args)

                            match applied:
                            case Ident(tpnme.raw.LAMBDA):
                                match args:
                                case List(Function(params, body)):
                                    typeDefs =
                                        params.collect:
                                            case Ident(name) as param: makeKindProjectorTypeDef(name.toTypeName).withSpan(param.span)

                                    if (typeDefs.length != params.length): fail() else: LambdaTypeTree(typeDefs, body)
                                case _: fail()
                            case _:
                                val (newArgs, tparams) = replaceKindProjectorPlaceholders(args)
                                lambdaAbstract(tparams, AppliedTypeTree(applied, newArgs))
                        else: AppliedTypeTree(applied, args)
            case _:
                if (not ctx.settings.XkindProjector.isDefault):
                    match t:
                    case Tuple(params):
                        val (newParams, tparams) = replaceKindProjectorPlaceholders(params)
                        if (tparams.isEmpty): t else: LambdaTypeTree(tparams, Tuple(newParams))
                    case _: t
                else: t

        private def typeProjection(t: Tree): Tree =
            accept(HASH)
            id = typeIdent()
            atSpan(startOffset(t), startOffset(id))(Select(t, id.name))

        open def argTypes(namedOK: Boolean, wildOK: Boolean, tupleOK: Boolean): List[Tree] =
            """   ArgTypes          ::=  TypeArg {‘,’ TypeArg}
                                      |  NamedTypeArg {‘,’ NamedTypeArg}
                  TypeArg           ::=  Type
                                     |   CaptureSet                       -- under captureChecking
                  NamedTypeArg      ::=  id ‘=’ TypeArg
                  NamesAndTypes     ::=  NameAndType {‘,’ NameAndType}
                  NameAndType       ::=  id ‘:’ Type
            """
            def wildCardCheck(gen: Tree): Tree =
                t = gen
                if wildOK: t else: rejectWildcardType(t)

            def argType() = wildCardCheck(typ())

            # This case is ambiguous w.r.t. an Object literal {}. But since CC is enabled, we probably expect it to designate the empty set
            def typeArg() =
                wildCardCheck:
                    if Feature.ccEnabled and `in`.token == LBRACE and not isDclIntroNext: #[ is this a capture set and not a refinement type? ]# concreteCapsType(captureSet())
                    else: typ()

            def namedTypeArg() =
                atSpan(`in`.offset):
                    name = ident()
                    accept(EQUALS)
                    NamedArg(name.toTypeName, typeArg())

            def nameAndType() =
                atSpan(`in`.offset):
                    name = ident()
                    acceptColon()
                    NamedArg(name, argType())

            if namedOK and (isIdent and `in`.lookahead.token == EQUALS): commaSeparated(() => namedTypeArg())
            else if tupleOK and isIdent and `in`.lookahead.isColon and sourceVersion.enablesNamedTuples:
                commaSeparated(() => nameAndType())
            else: commaSeparated(() => typeArg())
        end argTypes

        open def paramTypeOf(core: () => Tree): Tree =
            if `in`.token == ARROW or isPureArrow(nme.PUREARROW):
                isImpure = `in`.token == ARROW
                atSpan(`in`.skipToken()):
                    tp = if isImpure: core() else: capturesAndResult(core)
                    if isImpure and Feature.pureFunsEnabled: ImpureByNameTypeTree(tp) else: ByNameTypeTree(tp)
            else: core()

        open val funArgType: () => Tree = () => paramTypeOf(() => typ())
        """ FunArgType ::=  Type
                         |  `=>' Type
                         |  `->' [CaptureSet] Type
        """

        open def paramType(): Tree = paramTypeOf(paramValueType)
        """ ParamType  ::=  ParamValueType
                         |  `=>' ParamValueType
                         |  `->' [CaptureSet] ParamValueType
        """

        open def paramValueType(): Tree =
            """ ParamValueType ::= Type [`*']"""
            t = toplevelTyp()
            if isIdent(nme.raw.STAR):
                `in`.nextToken()
                atSpan(startOffset(t))(PostfixOp(t, Ident(tpnme.raw.STAR)))
            else: t

        open def typeArgs(namedOK: Boolean, wildOK: Boolean): List[Tree] =
            """ TypeArgs      ::= `[' TypeArg {`,' TypeArg} `]'
                NamedTypeArgs ::= `[' NamedTypeArg {`,' NamedTypeArg} `]'
            """
            inBracketsWithCommas(argTypes(namedOK, wildOK, tupleOK = False))

        open def refinement(indentOK: Boolean): List[Tree] =
            """ Refinement ::= `{' RefineStatSeq `}'"""
            if indentOK: inBracesOrIndented(refineStatSeq(), rewriteWithColon = True)
            else: inBraces(refineStatSeq())

        open def typeBounds(): TypeBoundsTree =
            """ TypeBounds ::= [`>:' TypeBound ] [`<:' TypeBound ]
                TypeBound  ::= Type
                             | CaptureSet -- under captureChecking
            """
            atSpan(`in`.offset)(TypeBoundsTree(bound(SUPERTYPE), bound(SUBTYPE)))

        private def bound(tok: Int): Tree =
            if `in`.token == tok:
                `in`.nextToken()
                if Feature.ccEnabled and `in`.token == LBRACE and not isDclIntroNext:
                    capsBound(captureSet(), isLowerBound = tok == SUPERTYPE)
                else: toplevelTyp()
            else: EmptyTree

        private def capsBound(refs: List[Tree], isLowerBound: Boolean = False): Tree =
            if isLowerBound and refs.isEmpty: #[ lower bounds with empty capture sets become a pure CapSet ]# Select(scalaDot(nme.caps), tpnme.CapSet)
            else: concreteCapsType(refs)

        open def typeAndCtxBounds(pname: TypeName): Tree =
            """ TypeAndCtxBounds  ::=  TypeBounds [`:` ContextBounds]"""
            t = typeBounds()
            cbs = contextBounds(pname)
            if (cbs.isEmpty): t else: atSpan((t.span `union` cbs.head.span).start)(ContextBounds(t, cbs))

        open def contextBound(pname: TypeName): Tree =
            """ ContextBound      ::=  Type [`as` id]"""
            start = `in`.offset
            t = toplevelTyp(inContextBound = True)

            ownName =
                if isIdent(nme.`as`) and sourceVersion.enablesNewGivens:
                    `in`.nextToken()
                    ident()
                else: EmptyTermName

            ContextBoundTypeTree(t, pname, ownName).withSpan:
                if t.span.exists: Span(t.span.start, end = `in`.lastOffset, point = t.span.end)
                else: Span(start, end = `in`.lastOffset, point = start)

        open def contextBounds(pname: TypeName): List[Tree] =
            """ ContextBounds     ::= ContextBound [`:` ContextBounds]
                                    | `{` ContextBound {`,` ContextBound} `}`
            """
            if `in`.isColon:
                `in`.nextToken()
                if `in`.token == LBRACE and sourceVersion.enablesNewGivens:
                    inBraces(commaSeparated(() => contextBound(pname)))
                else:
                    bound = contextBound(pname)

                    rest =
                        if `in`.isColon:
                            report.errorOrMigrationWarning(
                                em"Multiple context bounds should be enclosed in `{{ ... }}`",
                                `in`.sourcePos(),
                                MigrationVersion.GivenSyntax
                            )
                            contextBounds(pname)
                        else: Nil

                    bound :: rest
            else if `in`.token == VIEWBOUND:
                report.errorOrMigrationWarning(
                    em"view bounds `<%' are no longer supported, use a context bound `:' instead",
                    `in`.sourcePos(),
                    MigrationVersion.Scala2to3
                )
                atSpan(`in`.skipToken())(Function(Ident(pname) :: Nil, toplevelTyp())) :: contextBounds(pname)
            else: Nil

        open def typedOpt(): Tree =
            if `in`.isColon:
                `in`.nextToken()
                toplevelTyp()
            else: TypeTree().withSpan(Span(`in`.lastOffset))

        open def typeDependingOn(location: Location): Tree =
            if location.inParens: typ()
            else if location.inPattern: rejectWildcardType(refinedType(inPatternType = True))
            else: rejectWildcardType(infixType())

        #[ ----------- EXPRESSIONS ------------------------------------------------ ]#

        open def toBeContinued(altToken: Token): Boolean =
            """ Does the current conditional expression continue after
                the initially parsed (...) region?
            """
            inline def canContinue =  # not statement, so take as continued expr
                not `in`.canStartStatTokens.contains(`in`.token) or followedByToken(altToken)
            # scan ahead to see whether we find a `then` or `do`

            not `in`.isNewLine and not migrateTo3 and canContinue  # a newline token means the expression is finished  # old syntax
        end toBeContinued

        open def condExpr(altToken: Token): Tree =
            val t: Tree =
                if `in`.token == LPAREN:
                    inSepRegion(InOldCond)(#[ allow inferred NEWLINE for observeIndented below ]# atSpan(`in`.offset)(makeTupleOrParens(inParensWithCommas(commaSeparated(exprInParens))))).pipe: t =>
                        if `in`.token == altToken: t
                        else if toBeContinued(altToken):
                            inSepRegion(InCond):
                                expr1Rest(
                                    postfixExprRest(simpleExprRest(t, Location.Elsewhere), Location.Elsewhere),
                                    Location.Elsewhere
                                )
                        else:
                            if rewriteToNewSyntax(t.span): dropParensOrBraces(t.span.start, tokenString(altToken).nn)
                            `in`.observeIndented()
                            return t
                else if `in`.isNestedStart: expr().tap(_ => newLinesOpt())
                else: inSepRegion(InCond)(expr())

            if rewriteToOldSyntax(t.span.startPos): revertToParens(t)
            accept(altToken)
            t

        open val exprInParens: () => Tree = () => expr(Location.InParens)
        """ Expr              ::=  [`implicit'] FunParams (‘=>’ | ‘?=>’) Expr
                                |  TypTypeParamClause ‘=>’ Expr
                                |  ExprCaseClause
                                |  Expr1
            FunParams         ::=  Bindings
                                |  id
                                |  `_'
            ExprInParens      ::=  PostfixExpr `:' Type
                                |  Expr
            BlockResult       ::=  [‘implicit’] FunParams (‘=>’ | ‘?=>’) Block
                                |  TypTypeParamClause ‘=>’ Block
                                |  Expr1
            Expr1             ::=  [‘inline’] `if' `(' Expr `)' {nl} Expr [[semi] else Expr]
                                |  [‘inline’] `if' Expr `then' Expr [[semi] else Expr]
                                |  `while' `(' Expr `)' {nl} Expr
                                |  `while' Expr `do' Expr
                                |  `try' Expr Catches [`finally' Expr]
                                |  `try' Expr [`finally' Expr]
                                |  `throw' Expr
                                |  `return' [Expr]
                                |  ForExpr
                                |  [SimpleExpr `.'] id `=' Expr
                                |  PrefixOperator SimpleExpr `=' Expr
                                |  InfixExpr id [nl] `=' Expr                  -- only if language.postfixOps is enabled
                                |  SimpleExpr1 ArgumentExprs `=' Expr
                                |  PostfixExpr [Ascription]
                                |  ‘inline’ InfixExpr MatchClause
            Bindings          ::=  `(' [Binding {`,' Binding}] `)'
            Binding           ::=  (id | `_') [`:' Type]
            Ascription        ::=  `:' InfixType
                                |  `:' Annotation {Annotation}
                                |  `:' `_' `*'
            Catches           ::=  ‘catch’ (Expr | ExprCaseClause)
        """

        open val expr: () => Tree = () => expr(Location.Elsewhere)
        open def subExpr() = subPart(expr)

        open def expr(location: Location): Tree =
            start = `in`.offset
            match `in`.token:
            case IMPLICIT:
                report.errorOrMigrationWarning(
                    em"`implicit` lambdas are no longer supported, use a lambda with `?=>` instead",
                    `in`.sourcePos(),
                    MigrationVersion.Scala2Implicits
                )
                closure(start, location, modifiers(BitSet(IMPLICIT)))
            case LBRACKET:
                start = `in`.offset
                tparams = typeParamClause(ParamOwner.Type)
                arrowOffset = accept(ARROW)
                body = expr(location)
                if getFunction(body).isEmpty:
                    syntaxError(
                        em"Implementation restriction: polymorphic function literals must have a value parameter",
                        arrowOffset
                    )
                atSpan(start, arrowOffset)(PolyFunction(tparams, body))
            case CASE if Feature.isPreviewEnabled or `in`.featureEnabled(Feature.relaxedLambdaSyntax):
                singleCaseMatch()
            case _:
                saved = placeholderParams
                placeholderParams := Nil

                def wrapPlaceholders(t: Tree) =
                    try:
                        val (erasedParams, otherParams) = placeholderParams.partition(_.mods.`is`(Erased))
                        # erased placeholders come from named definitions created in exprsInParensOrBindings.
                        # They must be followed by a function arrow, so any such placeholders showing
                        # up here are errors.
                        for p in erasedParams: syntaxError(BadErased(), p.span)
                        if otherParams.isEmpty: t else: new WildcardFunction(otherParams.reverse, t)
                    finally: placeholderParams := saved

                t = expr1(location)
                if `in`.isArrow:
                    if `in`.currentRegion.isInstanceOf[Scanners.InCase] and location == Location.InBlock:
                        wrapPlaceholders(t)
                    else:
                        placeholderParams := Nil  # don't interpret `_' to the left of `=>` as placeholder
                        wrapPlaceholders(closureRest(start, location, convertToParams(t)))
                else if isWildcard(t):
                    placeholderParams := placeholderParams ::: saved
                    t
                else: wrapPlaceholders(t)

        open def expr1(location: Location = Location.Elsewhere): Tree =
            match `in`.token:
            case IF: ifExpr(`in`.offset, If)
            case WHILE:
                atSpan(`in`.skipToken()):
                    cond = condExpr(DO)
                    newLinesOpt()
                    body = subExpr()
                    WhileDo(cond, body)
            case DO:
                report.errorOrMigrationWarning(
                    em"`do <body> while <cond>` is no longer supported,\n              |use `while <body> ; <cond> do ()` instead.{rewriteNotice()}",
                    `in`.sourcePos(),
                    MigrationVersion.Scala2to3
                )
                start = `in`.skipToken()
                outerInMigratedDoWhile = inMigratedDoWhile
                inMigratedDoWhile := MigrationVersion.Scala2to3.needsPatch
                atSpan(start):
                    body = expr()
                    if (isStatSep): `in`.nextToken()
                    whileStart = `in`.offset
                    accept(WHILE)
                    cond = expr()
                    inMigratedDoWhile := outerInMigratedDoWhile
                    if MigrationVersion.Scala2to3.needsPatch:
                        patch(source, Span(start, start + 2), "while ({")
                        patch(source, Span(whileStart, whileStart + 5), ";")
                        match cond:
                        case Parens(_):
                            patch(source, Span(cond.span.start, cond.span.start + 1), "")
                            patch(source, Span(cond.span.end - 1, cond.span.end), "")
                        case _: ()
                        patch(source, cond.span.endPos, "}) ()")
                    WhileDo(Block(body, cond), unitLiteral)
            case TRY:
                tryOffset = `in`.offset
                atSpan(`in`.skipToken()):
                    body = expr()
                    val (handler, handlerStart) =
                        if `in`.token == CATCH:
                            span = `in`.offset
                            `in`.nextToken()
                            (if `in`.token == CASE: singleCaseMatch() else: subExpr(), span)
                        else: (EmptyTree, -1)
                    match handler:
                    case Block(Nil, EmptyTree):
                        assert(handlerStart != -1)
                        syntaxErrorOrIncomplete(EmptyCatchBlock(body), Span(handlerStart, endOffset(handler)))
                    case _: ()

                    finalizer =
                        if (`in`.token == FINALLY):
                            `in`.nextToken()
                            expr = subExpr()
                            if expr.span.exists: expr else: syntheticUnitLiteral  # finally without an expression
                        else:
                            if handler.isEmpty:
                                report.warning(EmptyCatchAndFinallyBlock(body), source.atSpan(Span(tryOffset, endOffset(body))))
                            EmptyTree

                    ParsedTry(body, handler, finalizer)
            case THROW: atSpan(`in`.skipToken())(Throw(expr()))
            case RETURN: atSpan(`in`.skipToken())(Return(if (isExprIntro): expr() else: EmptyTree, EmptyTree))
            case FOR: forExpr()
            case _:
                if isIdent(nme.inline) and not `in`.inModifierPosition() and `in`.canStartExprTokens.contains(`in`.lookahead.token):
                    start = `in`.skipToken()
                    match `in`.token:
                    case IF: ifExpr(start, InlineIf)
                    case _:
                        match postfixExpr():
                        case Match(scrut, cases) as t: InlineMatch(scrut, cases).withSpan(t.span)
                        case t:
                            syntaxError(em"`inline` must be followed by an `if` or a `match`", start)
                            t
                else: expr1Rest(postfixExpr(location), location)
        end expr1

        open def expr1Rest(t: Tree, location: Location): Tree =
            if `in`.token == EQUALS:
                match t:
                case Ident(_) | Select(_, _) | Apply(_, _) | PrefixOp(_, _) | PostfixOp(_, _):
                    atSpan(startOffset(t), `in`.skipToken()):
                        loc = if location.inArgs: location else: Location.Elsewhere
                        Assign(t, subPart(() => expr(loc)))
                case _: t
            else if `in`.isColon:
                `in`.nextToken()
                ascription(t, location)
            else: t

        open def ascription(t: Tree, location: Location): Tree =
            atSpan(startOffset(t)):
                match `in`.token:
                case USCORE if `in`.lookahead.isIdent(nme.raw.STAR):
                    uscoreStart = `in`.skipToken()
                    isVarargSplice = location.inArgs and followingIsVararg()
                    `in`.nextToken()
                    if isVarargSplice:
                        report.errorOrMigrationWarning(
                            em"The syntax `x: _*` is no longer supported for vararg splices; use `x*` instead{rewriteNotice(`3.4-migration`)}",
                            `in`.sourcePos(uscoreStart),
                            MigrationVersion.VarargSpliceAscription
                        )
                        if MigrationVersion.VarargSpliceAscription.needsPatch:
                            patch(source, Span(t.span.end, `in`.lastOffset), "*")
                    else if opStack.nonEmpty:
                        report.errorOrMigrationWarning(
                            em"`_*` can be used only for last argument of method application.\n                  |It is no longer allowed in operands of infix operations.",
                            `in`.sourcePos(uscoreStart),
                            MigrationVersion.Scala2to3
                        )
                    else: syntaxError(SeqWildcardPatternPos(), uscoreStart)
                    Typed(t, atSpan(uscoreStart)(Ident(tpnme.WILDCARD_STAR)))
                case AT if not location.inPattern: annotations().foldLeft(t)(Annotated)
                case _:
                    tpt = typeDependingOn(location)
                    if (isWildcard(t) and not location.inPattern):
                        val vd :: rest = (placeholderParams: @unchecked)
                        placeholderParams := cpy.ValDef(vd)(tpt = tpt).withSpan(vd.span.union(tpt.span)) :: rest
                    Typed(t, tpt)

        open def ifExpr(start: Offset, mkIf: (Tree, Tree, Tree) => If): If =
            """    `if' `(' Expr `)' {nl} Expr [[semi] else Expr]  -- Scala 2 compat
                   `if' Expr `then' Expr [[semi] else Expr]
            """
            atSpan(start, `in`.skipToken()):
                cond = condExpr(THEN)
                newLinesOpt()
                thenp = subExpr()

                elsep =
                    if (`in`.token == ELSE):
                        `in`.nextToken()
                        subExpr()
                    else: EmptyTree

                mkIf(cond, thenp, elsep)

        #[ When parsing (what will become) a sub sub match, that is,
         * when in a guard of case of a match, in a guard of case of a match;
         * we will eventually reach Scanners.handleNewLine at the end of the sub sub match
         * with an in.currentRegion of the shape `InCase +: Indented :+ InCase :+ Indented :+ ...`
         * if we did not do dropInnerCaseRegion.
         * In effect, a single outdent would be inserted by handleNewLine after the sub sub match.
         * This causes the remaining cases of the outer match to be included in the intermediate sub match.
         * For example:
         *    match
         *      case x1 if x1 match
         *        case y if y match
         *          case z => "a"
         *      case x2 => "b"
         * would become
         *    match
         *      case x1 if x1 match {
         *        case y if y match {
         *          case z => "a"
         *        }
         *        case x2 => "b"
         *     }
         * This issue is avoided by dropping the `InCase` region when parsing match clause,
         * since `Indented :+ Indented :+ ...` now allows handleNewLine to insert two outdents.
         * Note that this _could_ break previous code which relied on matches within guards
         * being considered as a separate region without explicit indentation.
        ]#
        private def dropInnerCaseRegion(): Unit =
            match `in`.currentRegion:
            case Indented(width, prefix, Scanners.InCase(r)): `in`.currentRegion := Indented(width, prefix, r)
            case Scanners.InCase(r): `in`.currentRegion := r
            case _: ()

        open def matchClause(t: Tree): Match =
            """    MatchClause ::= `match' `{' CaseClauses `}'
                                 | `match' ExprCaseClause
            """
            atSpan(startOffset(t), `in`.skipToken()):
                cases =
                    if `in`.featureEnabled(Feature.subCases):
                        dropInnerCaseRegion()
                        if `in`.token == CASE: caseClause(exprOnly = True) :: Nil  # single case without new line
                        else: inBracesOrIndented(caseClauses(() => caseClause()))
                    else: inBracesOrIndented(caseClauses(() => caseClause()))

                Match(t, cases)

        open def matchType(t: Tree): MatchTypeTree =
            """    `match' <<< TypeCaseClauses >>>"""
            atSpan(startOffset(t), accept(MATCH)):
                MatchTypeTree(EmptyTree, t, inBracesOrIndented(caseClauses(typeCaseClause)))

        open def funParams(mods: Modifiers, location: Location): List[Tree] =
            """ FunParams         ::=  Bindings
                                   |   id
                                   |   `_'
                Bindings          ::=  `(' [Binding {`,' Binding}] `)'
            """
            if `in`.token == LPAREN:
                `in`.nextToken()
                if `in`.token == RPAREN: Nil
                else:
                    try: commaSeparated(() => binding(mods))
                    finally: accept(RPAREN)
            else:
                start = `in`.offset
                name = bindingName()

                t =
                    if ((`in`.token == COLONop or `in`.token == COLONfollow) and location == Location.InBlock):
                        report.errorOrMigrationWarning(
                            em"This syntax is no longer supported; parameter needs to be enclosed in (...){rewriteNotice(`future-migration`)}",
                            source.atSpan(Span(start, `in`.lastOffset)),
                            MigrationVersion.ParameterEnclosedByParenthesis
                        )
                        `in`.nextToken()
                        t = infixType()
                        if MigrationVersion.ParameterEnclosedByParenthesis.needsPatch:
                            patch(source, Span(start), "(")
                            patch(source, Span(`in`.lastOffset), ")")
                        t
                    else: TypeTree()

                (atSpan(start)(makeParameter(name, t, mods))) :: Nil

        open def binding(mods: Modifiers): ValDef =
            """  Binding           ::= [`erased`] (id | `_') [`:' Type]"""
            atSpan(`in`.offset):
                mods1 = if isErased: addModifier(mods) else: mods
                makeParameter(bindingName(), typedOpt(), mods1)

        open def bindingName(): TermName =
            if (`in`.token == USCORE):
                `in`.nextToken()
                WildcardParamName.fresh()
            else: ident()

        open def closure(start: Int, location: Location, implicitMods: Modifiers): Tree =
            """ Expr         ::= [‘implicit’] FunParams `=>' Expr
                BlockResult  ::= implicit id [`:' InfixType] `=>' Block // Scala2 only
            """
            closureRest(start, location, funParams(implicitMods, location))

        open def closureRest(start: Int, location: Location, params: List[Tree]): Tree =
            atSpan(start, `in`.offset):
                if `in`.token == CTXARROW:
                    if params.isEmpty:
                        syntaxError(
                            em"context function literals require at least one formal parameter",
                            Span(start, `in`.lastOffset)
                        )
                    `in`.nextToken()
                else: accept(ARROW)

                body =
                    if location == Location.InBlock: block()
                    else if location == Location.InColonArg and `in`.token == INDENT: blockExpr()
                    else: expr()

                Function(params, body)

        open def postfixExpr(location: Location = Location.Elsewhere): Tree =
            """ PostfixExpr   ::= InfixExpr [id [nl]]
                InfixExpr     ::= PrefixExpr
                                | InfixExpr id [nl] InfixExpr
                                | InfixExpr id ColonArgument
                                | InfixExpr MatchClause
            """
            t = postfixExprRest(prefixExpr(location), location)
            if location.inArgs and followingIsVararg():
                Typed(t, atSpan(`in`.skipToken())(Ident(tpnme.WILDCARD_STAR)))
            else: t

        open def postfixExprRest(t: Tree, location: Location): Tree =
            infixOps(
                t,
                `in`.canStartExprTokens,
                prefixExpr,
                location,
                ParseKind.Expr,
                isOperator = not (location.inArgs and followingIsVararg()) and nextCanFollowOperator(canStartInfixExprTokens)
            )

        open val prefixExpr: Location => Tree =
            """ PrefixExpr       ::= [PrefixOperator'] SimpleExpr
                PrefixOperator   ::=  ‘-’ | ‘+’ | ‘~’ | ‘!’ (if not backquoted)
            """
            location =>
                if:
                    `in`.token == IDENTIFIER and nme.raw.isUnary(`in`.name) and:
                        lookahead = `in`.lookahead
                        `in`.canStartExprTokens.contains(lookahead.token) and lookahead.lineOffset < 0
                :
                    if isNegatedNumber: simpleExprRest(literal(start = `in`.skipToken()), location, canApply = True)
                    else: atSpan(`in`.offset)(PrefixOp(termIdent(), simpleExpr(location)))
                else: simpleExpr(location)

        open def simpleExpr(location: Location): Tree =
            """ SimpleExpr    ::= ‘new’ ConstrApp {`with` ConstrApp} [TemplateBody]
                               |  ‘new’ TemplateBody
                               |  BlockExpr
                               |  ExprSplice
                               |  Quoted
                               |  quoteId
                               |  SimpleExpr1 [`_`]
                SimpleExpr1   ::= literal
                               |  xmlLiteral
                               |  SimpleRef
                               |  `(` [ExprsInParens] `)`
                               |  SimpleExpr `.` id
                               |  SimpleExpr `.` MatchClause
                               |  SimpleExpr (TypeArgs | NamedTypeArgs)
                               |  SimpleExpr1 ArgumentExprs
                               |  SimpleExpr1 ColonArgument
                ColonArgument ::= colon {LambdaStart}
                                  indent (CaseClauses | Block) outdent
                               |  colon LambdaStart {LambdaStart} expr ENDlambda
                               |  colon ExprCaseClause
                LambdaStart   ::= FunParams (‘=>’ | ‘?=>’)
                               |  TypTypeParamClause ‘=>’
                ColonArgBody  ::= indent (CaseClauses | Block) outdent
                Quoted        ::= ‘'’ ‘{’ Block ‘}’
                               |  ‘'’ ‘[’ Type ‘]’
            """
            var canApply := True

            t =
                match `in`.token:
                case XMLSTART: xmlLiteral()
                case IDENTIFIER: if (isSplice): splice(isType = False) else: simpleRef()
                case BACKQUOTED_IDENT | THIS | SUPER: simpleRef()
                case USCORE:
                    start = `in`.skipToken()
                    pname = WildcardParamName.fresh()
                    param = ValDef(pname, TypeTree(), EmptyTree).withFlags(SyntheticTermParam).withSpan(Span(start))
                    placeholderParams := param :: placeholderParams
                    atSpan(start)(Ident(pname))
                case LPAREN: atSpan(`in`.offset)(makeTupleOrParens(inParensWithCommas(exprsInParensOrBindings())))
                case LBRACE | INDENT:
                    canApply := False
                    blockExpr()
                case QUOTE: quote(location.inPattern)
                case NEW:
                    canApply := False
                    newExpr()
                case MACRO:
                    start = `in`.skipToken()
                    MacroTree(simpleExpr(Location.Elsewhere))
                case _:
                    if isLiteral: literal()
                    else if `in`.isColon:
                        syntaxError(IllegalStartSimpleExpr(tokenString(`in`.token).nn))
                        `in`.nextToken()
                        simpleExpr(location)
                    else:
                        start = `in`.lastOffset
                        syntaxErrorOrIncomplete(IllegalStartSimpleExpr(tokenString(`in`.token).nn), expectedOffset)
                        errorTermTree(start)

            simpleExprRest(t, location, canApply)

        open def simpleExprRest(t: Tree, location: Location, canApply: Boolean = True): Tree =
            if (canApply): argumentStart()
            match `in`.token:
            case DOT:
                match t:
                case Number(n, _) if n(0) == c'-':
                    start = t.span.start
                    span = Span(start, `in`.lastOffset)
                    warning(IllegalLiteral(ambiguous = True), start)
                    unpatch(ctx.compilationUnit.source, span)
                    patch(span, s"({n})")
                case Literal(const) if testChar(t.span.start, c'-') and (const.tag == LongTag or const.tag == FloatTag or const.tag == DoubleTag):
                    start = t.span.start
                    span = Span(start, `in`.lastOffset)
                    warning(IllegalLiteral(ambiguous = True), start)
                    unpatch(ctx.compilationUnit.source, span)
                    text = source.textContent().substring(start, span.end)
                    patch(span, s"({text})")
                case _: ()
                `in`.nextToken()
                simpleExprRest(selectorOrMatch(t), location, canApply = True)
            case LBRACKET:
                tapp = atSpan(startOffset(t), `in`.offset)(TypeApply(t, typeArgs(namedOK = True, wildOK = False)))
                simpleExprRest(tapp, location, canApply = True)
            case LPAREN | LBRACE | INDENT if canApply:
                app = atSpan(startOffset(t), `in`.offset)(mkApply(t, argumentExprs()))
                if `in`.rewriteToIndent:
                    match app:
                    case Apply(Apply(_, List(Block(_, _))), List(Block(_, _) as blk)):
                        unpatch(blk.srcPos.sourcePos.source, Span(blk.span.start, blk.span.start + 1))
                        unpatch(blk.srcPos.sourcePos.source, Span(blk.span.end, blk.span.end + 1))
                    case _: ()
                simpleExprRest(app, location, canApply = True)
            case USCORE: atSpan(startOffset(t), `in`.skipToken())(PostfixOp(t, Ident(nme.WILDCARD)))
            case _:
                if `in`.isColon and location == Location.InParens and followingIsLambdaParams():
                    match t:
                    case Ident(name) as id:
                        if name.`is`(WildcardParamName):
                            assert(name == placeholderParams.head.name)
                            placeholderParams := placeholderParams.tail
                        atSpan(startOffset(id)):
                            makeParameter(name.asTermName, typedOpt(), Modifiers(), isBackquoted = isBackquoted(id))
                    case _: t
                else:
                    match detectColonLambda:
                    case Some(parseExpr):
                        app = atSpan(startOffset(t), `in`.skipToken())(Apply(t, parseExpr() :: Nil))
                        simpleExprRest(app, location, canApply = True)
                    case `None`: t
        end simpleExprRest

        open def newExpr(): Tree =
            """ SimpleExpr    ::=  ‘new’ ConstrApp {`with` ConstrApp} [TemplateBody]
                                |  ‘new’ TemplateBody
            """
            start = `in`.skipToken()

            def reposition(t: Tree) =
                end = if t.span.exists: `in`.lastOffset `max` t.span.end else: `in`.lastOffset
                t.withSpan(Span(start, end))

            possibleTemplateStart()
            parents = if `in`.isNestedStart: Nil else: constrApps(exclude = COMMA)
            colonized = possibleTemplateStart(isNew = True)
            match parents:
            case parent :: Nil if not `in`.isNestedStart:
                reposition:
                    if colonized:
                        New(Template(emptyConstructor, parents, derived = Nil, _self_ = EmptyValDef, body = Nil))
                    else if parent.isType: ensureApplied(wrapNew(parent))
                    else: parent
            case parents:
                # With brace syntax, the last token consumed by a parser is }, but with indent syntax,
                # the last token consumed by a parser is OUTDENT, which causes mismatching spans, so don't update end.
                indented = `in`.token == INDENT

                body =
                    tbo = templateBodyOpt(emptyConstructor, parents, derived = Nil)
                    if indented: tbo.withSpan(tbo.span.withStart(start)) else: reposition(tbo)

                New(body)
        end newExpr

        open def exprsInParensOrBindings(): List[Tree] =
            """   ExprsInParens     ::=  ExprInParens {`,' ExprInParens}
                                     |   NamedExprInParens {‘,’ NamedExprInParens}
                  Bindings          ::=  Binding {`,' Binding}
                  NamedExprInParens ::=  id '=' ExprInParens
            """
            if `in`.token == RPAREN: Nil
            else:
                `in`.currentRegion.withCommasExpected:
                    def exprOrBinding() =
                        if isErased:
                            param = binding(Modifiers())
                            placeholderParams := param :: placeholderParams
                            # Add the binding to placeholderParams, so that we can check for
                            # leakage in checkNoEscapingPlaceholders
                            param
                        else: maybeNamed(exprInParens)()

                    commaSeparatedRest(exprOrBinding(), exprOrBinding)

        open def parArgumentExprs(): (List[Tree], Boolean) =
            """ ParArgumentExprs ::= `(' [‘using’] [ExprsInParens] `)'
                                  |  `(' [ExprsInParens `,'] PostfixExpr `*' ')'
            """
            inParensWithCommas:
                if `in`.token == RPAREN: (Nil, False)
                else if isIdent(nme.`using`):
                    `in`.nextToken()
                    (commaSeparated(argumentExpr), True)
                else: (commaSeparated(argumentExpr), False)

        open def argumentExprs(): (List[Tree], Boolean) =
            """ ArgumentExprs ::= ParArgumentExprs
                               |  [nl] BlockExpr
            """
            if (`in`.isNestedStart): (blockExpr() :: Nil, False) else: parArgumentExprs()

        open def mkApply(fn: Tree, args: (List[Tree], Boolean)): Tree =
            res = Apply(fn, args._1)
            if args._2: res.setApplyKind(ApplyKind.Using)
            # `Apply.srcName` already reads the name off a `Select`/`Ident` callee, so an
            # attachment is only needed for a nested `Apply` (e.g. `test("arg"):`), whose
            # own name would otherwise be out of reach.
            if `in`.featureEnabled(Feature.methodBlockEndMarkers):
                match fn:
                case (fn: Apply):
                    name = fn.srcName
                    if not name.isEmpty: res.putAttachment(untpd.MethodName, name)
                case _: ()
            res

        open val argumentExpr: () => Tree =
            () =>
                match expr(Location.InArgs):
                case Assign(Ident(id), rhs) as arg: cpy.NamedArg(arg)(id, rhs)
                case arg: arg

        open def argumentExprss(fn: Tree): Tree =
            """ ArgumentExprss ::= {ArgumentExprs}"""
            argumentStart()
            if (`in`.token == LPAREN or `in`.isNestedStart): argumentExprss(mkApply(fn, argumentExprs()))
            else: fn

        open def parArgumentExprss(fn: Tree): Tree =
            """ ParArgumentExprss ::= {ParArgumentExprs}

                Special treatment for arguments to primary constructor annotations.
                (...) is considered an argument only if it does not look like a formal
                parameter list, i.e. does not start with `( <annot>* <mod>* ident : `
                Furthermore, `()` is considered a annotation argument only if it comes first.
            """
            def isLegalAnnotArg: Boolean =
                lookahead = `in`.LookaheadScanner()
                (lookahead.token == LPAREN) and:
                    lookahead.nextToken()
                    if (lookahead.token == RPAREN): not fn.isInstanceOf[Trees.Apply[?]]  # allow one () as annotation argument
                    else if lookahead.token == IDENTIFIER:
                        lookahead.nextToken()
                        not lookahead.isColon
                    else: `in`.canStartExprTokens.contains(lookahead.token)

            if (`in`.token == LPAREN and (not inClassConstrAnnots or isLegalAnnotArg)):
                parArgumentExprss(atSpan(startOffset(fn))(mkApply(fn, parArgumentExprs())))
            else: fn

        open def blockExpr(): Tree =
            """ BlockExpr     ::= <<< (CaseClauses | Block) >>>"""
            atSpan(`in`.offset):
                simplify = `in`.token == INDENT
                inDefScopeBraces:
                    if (`in`.token == CASE): Match(EmptyTree, caseClauses(() => caseClause())) else: block(simplify)

        open def block(simplify: Boolean = False): Tree =
            """ Block ::= BlockStatSeq
                @note  Return tree does not have a defined span.
            """
            stats = blockStatSeq()
            def isExpr(stat: Tree) = not (stat.isDef or stat.isInstanceOf[Import])
            if (stats.nonEmpty and isExpr(stats.last)):
                inits = stats.init
                last = stats.last
                if (inits.isEmpty and (simplify or last.isInstanceOf[Block])): last else: Block(inits, last)
            else: Block(stats, EmptyTree)

        open def guard(): Tree =
            """ Guard ::= if PostfixExpr"""
            if (`in`.token == IF):
                `in`.nextToken()
                postfixExpr(Location.InGuard)
            else: EmptyTree

        open def enumerators(): List[Tree] =
            """ Enumerators ::= Generator {semi Enumerator | Guard}"""
            if sourceVersion.enablesBetterFors: aliasesUntilGenerator() ++ enumeratorsRest()
            else: generator() :: enumeratorsRest()

        open def enumeratorsRest(): List[Tree] =
            if (isStatSep):
                `in`.nextToken()
                if (`in`.token == DO or `in`.token == YIELD or `in`.token == RBRACE): Nil
                else: enumerator() :: enumeratorsRest()
            else if (`in`.token == IF): guard() :: enumeratorsRest()
            else: Nil

        open def enumerator(): Tree =
            """ Enumerator  ::=  Generator
                              |  Guard {Guard}
                              |  Pattern1 `=' Expr
            """
            if (`in`.token == IF): guard()
            else if (`in`.token == CASE): generator()
            else:
                pat = pattern1()
                if (`in`.token == EQUALS): atSpan(startOffset(pat), `in`.skipToken())(GenAlias(pat, subExpr()))
                else: generatorRest(pat, casePat = False)

        open def generator(): Tree =
            """ Generator   ::=  [‘case’] Pattern `<-' Expr"""
            casePat =
                if (`in`.token == CASE):
                    `in`.nextToken()
                    True
                else: False

            generatorRest(pattern1(), casePat)

        open def generatorRest(pat: Tree, casePat: Boolean): GenFrom =
            atSpan(startOffset(pat), accept(LARROW)):
                checkMode =
                    if casePat: GenCheckMode.FilterAlways
                    else if sourceVersion.isAtLeast(`3.4`): GenCheckMode.Check
                    else if sourceVersion.isAtLeast(`3.2`): GenCheckMode.CheckAndFilter
                    else: GenCheckMode.FilterNow
                # filter on source version < 3.2, for backward compat

                GenFrom(pat, subExpr(), checkMode)

        open def aliasesUntilGenerator(): List[Tree] =
            if `in`.token == CASE: generator() :: Nil
            else:
                pat = pattern1()
                if `in`.token == EQUALS:
                    atSpan(startOffset(pat), `in`.skipToken())(GenAlias(pat, subExpr())) :: local:
                        if (isStatSep): `in`.nextToken()
                        aliasesUntilGenerator()
                else: generatorRest(pat, casePat = False) :: Nil

        open def forExpr(): Tree =
            """ ForExpr  ::=  ‘for’ ‘(’ Enumerators ‘)’ {nl} [‘do‘ | ‘yield’] Expr
                           |  ‘for’ ‘{’ Enumerators ‘}’ {nl} [‘do‘ | ‘yield’] Expr
                           |  ‘for’     Enumerators          (‘do‘ | ‘yield’) Expr
            """
            atSpan(`in`.skipToken()):
                var wrappedEnums := True
                start = `in`.offset
                forEnd = `in`.lastOffset
                leading = `in`.token

                enums =
                    if (leading == LBRACE or leading == LPAREN and followingIsEnclosedGenerators()):
                        `in`.nextToken()

                        res =
                            if (leading == LBRACE or `in`.token == CASE): enumerators()
                            else:
                                pats = patternsOpt()

                                pat =
                                    if (`in`.token == RPAREN or pats.length > 1):
                                        wrappedEnums := False
                                        accept(RPAREN)
                                        atSpan(start)(makeTupleOrParens(pats))  # note: alternatives `|' need to be weeded out by typer.
                                    else: pats.head

                                generatorRest(pat, casePat = False) :: enumeratorsRest()

                        if (wrappedEnums):
                            closingOnNewLine = `in`.isAfterLineEnd
                            accept(leading + 1)

                            def hasMultiLineEnum =
                                res.exists: t =>
                                    pos = t.sourcePos
                                    pos.startLine < pos.endLine

                            if `in`.newSyntax and `in`.rewrite and (leading == LBRACE or not hasMultiLineEnum):
                                # Don't rewrite if that could change meaning of newlines
                                newLinesOpt()
                                dropParensOrBraces(start, if (`in`.token == YIELD or `in`.token == DO): "" else: "do")
                        `in`.observeIndented()
                        res
                    else:
                        wrappedEnums := False
                        if (`in`.token == INDENT): inBracesOrIndented(enumerators())
                        else:
                            ts = inSepRegion(InFor)(enumerators())
                            if (rewriteToOldSyntax(Span(start)) and ts.nonEmpty):
                                if (ts.head.sourcePos.startLine != ts.last.sourcePos.startLine):
                                    patch(source, Span(forEnd), " {")
                                    patch(source, Span(`in`.offset), "} ")
                                else:
                                    patch(source, ts.head.span.startPos, "(")
                                    patch(source, ts.last.span.endPos, ")")
                            ts

                newLinesOpt()
                if (`in`.token == YIELD):
                    `in`.nextToken()
                    ForYield(enums, subExpr())
                else if (`in`.token == DO):
                    if (rewriteToOldSyntax()): dropTerminator()
                    `in`.nextToken()
                    ForDo(enums, subExpr())
                else:
                    if (not wrappedEnums): syntaxErrorOrIncomplete(YieldOrDoExpectedInForComprehension())
                    ForDo(enums, expr())

        open def caseClauses(clause: () => CaseDef): List[CaseDef] =
            """ CaseClauses         ::= CaseClause {CaseClause}
                TypeCaseClauses     ::= TypeCaseClause {TypeCaseClause}
            """
            buf = new ListBuffer[CaseDef]
            buf += clause()
            while (`in`.token == CASE): buf += clause()
            buf.toList

        open def caseClause(exprOnly: Boolean = False): CaseDef =
            """ CaseClause        ::= ‘case’ Pattern [Guard] (‘if’ InfixExpr MatchClause | `=>' Block)
                ExprCaseClause    ::= ‘case’ Pattern [Guard] (‘if’ InfixExpr MatchClause | `=>' Expr)
            """
            atSpan(`in`.offset):
                val (pat, grd) =
                    inSepRegion(InCase):
                        `in`.currentRegion.proposeKnownWidth(`in`.indentWidth(`in`.offset), CASE)
                        accept(CASE)
                        (withinMatchPattern(pattern()), guard())
                var grd1 := grd  # may be reset to EmptyTree (and used as sub match body instead) if there is no leading ARROW
                tok = `in`.token

                extension (_self_ : Tree):
                    def asSubMatch: Tree =
                        match _self_ :
                        case Match(sel, cases) if `in`.featureEnabled(Feature.subCases):
                            if `in`.isStatSep: `in`.nextToken()  # else may have been consumed by sub sub match
                            SubMatch(sel, cases)
                        case _:
                            syntaxErrorOrIncomplete(ExpectedTokenButFound(ARROW, tok))
                            atSpan(_self_.span)(Block(Nil, EmptyTree))

                body =
                    match tok:
                    case ARROW:
                        atSpan(`in`.skipToken()):
                            if exprOnly:
                                if `in`.token == ENDlambda:
                                    `in`.token := NEWLINE
                                    `in`.observeIndented()
                                if `in`.indentSyntax and `in`.isAfterLineEnd and `in`.token != INDENT:
                                    warning:
                                        em"Misleading indentation: this expression forms part of the preceding case.\n                          |If this is intended, it should be indented for clarity.\n                          |Otherwise, if the handler is intended to be empty, use a multi-line match or catch with\n                          |an indented case."
                                expr()
                            else: block()
                    case IF:
                        offset = `in`.skipToken()
                        # a sub match after a guard is parsed the same as one without
                        atSpan(offset):
                            inSepRegion(InCase):
                                `in`.currentRegion.proposeKnownWidth(`in`.indentWidth(offset), IF)
                                postfixExpr(Location.InGuard)
                            .asSubMatch
                    case other:
                        # the guard is reinterpreted as a sub-match when there is no leading IF or ARROW token
                        t = grd1.asSubMatch
                        grd1 := EmptyTree
                        t

                CaseDef(pat, grd1, body)

        open def singleCaseMatch() = Match(EmptyTree, caseClause(exprOnly = True) :: Nil)

        open def typeCaseClause(): CaseDef =
            """ TypeCaseClause     ::= ‘case’ (InfixType | ‘_’) ‘=>’ Type [semi]"""
            atSpan(`in`.offset):
                pat =
                    inSepRegion(InCase):
                        `in`.currentRegion.proposeKnownWidth(`in`.indentWidth(`in`.offset), CASE)
                        accept(CASE)
                        match `in`.token:
                        case USCORE if `in`.lookahead.isArrow:
                            start = `in`.skipToken()
                            Ident(tpnme.WILDCARD).withSpan(Span(start, `in`.lastOffset, start))
                        case _: withinMatchPattern(rejectWildcardType(infixType()))

                CaseDef(pat, EmptyTree, local:
                    atSpan(accept(ARROW)):
                        t = rejectWildcardType(typ())
                        `in`.observeOutdented()
                        if `in`.token == SEMI: `in`.nextToken()
                        newLinesOptWhenFollowedBy(CASE)
                        t
                )

        #[ -------- PATTERNS ------------------------------------------- ]#

        open def pattern(location: Location = Location.InPattern): Tree =
            """  Pattern           ::=  Pattern1 { `|' Pattern1 }"""
            pat = pattern1(location)
            if (isIdent(nme.raw.BAR)): atSpan(startOffset(pat))(Alternative(pat :: patternAlts(location)))
            else: pat

        open def patternAlts(location: Location): List[Tree] =
            if (isIdent(nme.raw.BAR)):
                `in`.nextToken()
                pattern1(location) :: patternAlts(location)
            else: Nil

        # After a pattern, accept colon and type or ascription per tree.
        # Warn if old style ascription after pattern that is not a simple name.
        # Warn mildly for case X: String, that is, introducing a "constant" id in a typed pattern.
        open def checkedAscription(pat: Tree, inPattern: Boolean = True)(tree: => Tree): Tree =
            atColon = `in`.isColon
            tree.tap: tree =>
                if atColon:
                    isIdent =
                        match unsplice(pat):
                        case (x: Ident):
                            if inPattern and not x.name.isVarPattern:
                                tpt =
                                    match tree:
                                    case Typed(_, tpt): i"{tpt}"
                                    case _: "T"

                                report.warning(
                                    em"Typed pattern is not a variable pattern but could be written `{x.name} @ (_: {tpt})`",
                                    pat.sourcePos
                                )
                            True
                        case _: False

                    if not isIdent and not pat.isInstanceOf[Number]:
                        report.errorOrMigrationWarning(
                            em"Type ascriptions after patterns other than:\n                  |  * variable pattern, e.g. `case x: String =>`\n                  |  * number literal pattern, e.g. `case 10.5: Double =>`\n                  |are no longer supported. Remove the type ascription or move it to a separate variable pattern.",
                            pat.sourcePos,
                            MigrationVersion.AscriptionAfterPattern
                        )

        open def pattern1(location: Location = Location.InPattern): Tree =
            """  Pattern1     ::= PatVar `:` RefinedType
                                | [‘-’] integerLiteral `:` RefinedType
                                | [‘-’] floatingPointLiteral `:` RefinedType
                                | Pattern2
            """
            pat = pattern2(location)

            inline def maybeAscription =
                if `in`.isColon:
                    `in`.nextToken()
                    ascription(pat, location)
                else: pat

            checkedAscription(pat, inPattern = True)(maybeAscription)

        open def pattern3(location: Location): Tree =
            """  Pattern3    ::=  InfixPattern"""
            p = infixPattern()
            if followingIsVararg():
                start = `in`.skipToken()
                if location.inArgs:
                    match p:
                    case Ident(name) as p if name.isVarPattern: Typed(p, atSpan(start)(Ident(tpnme.WILDCARD_STAR)))
                    case _:
                        syntaxError(em"`*` must follow pattern variable", start)
                        p
                else:
                    syntaxError(em"bad use of `*` - sequence pattern not allowed here", start)
                    p
            else: p

        open val pattern2: Location => Tree =
            """  Pattern2    ::=  [id `@'] Pattern3"""
            location =>
                match pattern3(location):
                case Ident(name) as p if `in`.token == AT:
                    offset = `in`.skipToken()
                    match pattern3(location):
                    case Bind(nme.WILDCARD, pt1: Typed) as pt if pt.mods.`is`(Given):
                        atSpan(startOffset(p), 0)(Bind(name, pt1).withMods(pt.mods))
                    case Typed(Ident(nme.WILDCARD), Ident(tpnme.WILDCARD_STAR) as pt):
                        atSpan(startOffset(p), 0)(Typed(p, pt))
                    case pt: atSpan(startOffset(p), 0)(Bind(name, pt))
                case p: p

        open def infixPattern(): Tree =
            """  InfixPattern ::= SimplePattern {id [nl] SimplePattern}"""
            infixOps(
                simplePattern(),
                `in`.canStartExprTokens,
                simplePatternFn,
                Location.InPattern,
                ParseKind.Pattern,
                isOperator = (`in`.name: TermName | Null) != (nme.raw.BAR: TermName | Null) and not followingIsVararg() and nextCanFollowOperator(canStartPatternTokens)
            )

        open def simplePattern(): Tree =
            """ SimplePattern    ::= PatVar
                                  |  Literal
                                  |  Quoted
                                  |  XmlPattern
                                  |  `(' [Patterns | NamedPatterns] `)'
                                  |  SimplePattern1 [TypeArgs] [ArgumentPatterns]
                                  |  ‘given’ RefinedType
                SimplePattern1   ::= SimpleRef
                                  |  SimplePattern1 `.' id
                PatVar           ::= id
                                  |  `_'
            """
            match `in`.token:
            case IDENTIFIER | BACKQUOTED_IDENT | THIS | SUPER:
                if isNegatedNumber: literal(start = `in`.skipToken()) else: simplePatternRest(simpleRef())
            case USCORE: wildcardIdent()
            case LPAREN: atSpan(`in`.offset)(makeTupleOrParens(inParensWithCommas(patternsOpt())))
            case QUOTE: simpleExpr(Location.InPattern)
            case XMLSTART: xmlLiteralPattern()
            case GIVEN:
                atSpan(`in`.offset):
                    givenMod = atSpan(`in`.skipToken())(Mod.Given())
                    typed = Typed(Ident(nme.WILDCARD), refinedType(inPatternType = True))
                    Bind(nme.WILDCARD, typed).withMods(addMod(Modifiers(), givenMod))
            case _:
                if (isLiteral): literal(inPattern = True)
                else:
                    start = `in`.lastOffset
                    syntaxErrorOrIncomplete(IllegalStartOfSimplePattern(), expectedOffset)
                    atSpan(Span(start, `in`.offset))(Ident(nme.WILDCARD))

        open val simplePatternFn: Location => Tree = _ => simplePattern()

        open def simplePatternRest(t: Tree): Tree =
            if `in`.token == DOT:
                `in`.nextToken()
                simplePatternRest(selector(t))
            else:
                var p := t
                if (`in`.token == LBRACKET):
                    p := atSpan(startOffset(t), `in`.offset)(TypeApply(p, typeArgs(namedOK = False, wildOK = False)))
                if (`in`.token == LPAREN): p := atSpan(startOffset(t), `in`.offset)(Apply(p, argumentPatterns()))
                match p:
                case (nt: NameTree) if isVarPattern(nt): nt.checkPatternName
                case p: p

        open def patterns(location: Location = Location.InPattern): List[Tree] =
            """ Patterns          ::=  Pattern [`,' Pattern]
                                    |  NamedPattern {‘,’ NamedPattern}
                NamedPattern      ::=  id '=' Pattern
            """
            commaSeparated(maybeNamed(() => pattern(location)))

        # check that patterns are all named or all unnamed is done at desugaring

        open def patternsOpt(location: Location = Location.InPattern): List[Tree] =
            if (`in`.token == RPAREN): Nil else: patterns(location)

        open def argumentPatterns(): List[Tree] =
            """ ArgumentPatterns  ::=  ‘(’ [Patterns] ‘)’
                                    |  ‘(’ [Patterns ‘,’] PatVar ‘*’ [‘,’ Patterns] ‘)’

                -- It is checked in Typer that there are no repeated PatVar arguments.
            """
            inParensWithCommas(patternsOpt(Location.InPatternArgs))

        #[ -------- MODIFIERS and ANNOTATIONS ------------------------------------------- ]#

        private def modOfToken(tok: Int, name: Name): Mod =
            match tok:
            case ABSTRACT: Mod.Abstract()
            case FINAL: Mod.Final()
            case IMPLICIT: Mod.Implicit()
            case GIVEN: Mod.Given()
            case LAZY: Mod.Lazy()
            case OVERRIDE: Mod.Override()
            case PRIVATE: Mod.Private()
            case PROTECTED: Mod.Protected()
            case SEALED: Mod.Sealed()
            case IDENTIFIER:
                match name:
                case nme.inline: Mod.Inline()
                case nme.opaque: Mod.Opaque()
                case nme.open: Mod.Open()
                case nme.transparent: Mod.Transparent()
                case nme.infix: Mod.Infix()
                case nme.tracked: Mod.Tracked()
                case nme.into: Mod.Into()
                case nme.erased if `in`.erasedEnabled: Mod.Erased()
                case nme.update if Feature.ccEnabled: Mod.Update()

        private def normalize(mods: Modifiers): Modifiers =
            """ Drop `private' modifier when followed by a qualifier.
                Contract `abstract' and `override' to ABSOVERRIDE
            """
            if (mods.`is`(Private) and mods.hasPrivateWithin): normalize(mods &~ Private)
            else if (mods.isAllOf(AbstractOverride)): normalize(addFlag(mods &~ AbstractOverride, AbsOverride))
            else: mods

        private def addModifier(mods: Modifiers): Modifiers =
            tok = `in`.token
            name = `in`.name
            if isConsume:
                consumeAnnot = atSpan(`in`.skipToken())(makeConsumeAnnot())
                mods.withAddedAnnotation(consumeAnnot)
            else:
                mod = atSpan(`in`.skipToken())(modOfToken(tok, name.nn))
                if mods.isOneOf(mod.flags):
                    syntaxError(RepeatedModifier(mod.flags.flagsString, source, mod.span), mod.span)
                addMod(mods, mod)

        open def addFlag(mods: Modifiers, flag: FlagSet): Modifiers =
            mods.withAddedFlags(flag, Span(`in`.offset))

        open def addMod(mods: Modifiers, mod: Mod): Modifiers =
            """ Always add the syntactic `mod`, but check and conditionally add semantic `mod.flags`"""
            addFlag(mods, mod.flags).withAddedMod(mod)

        open def accessQualifierOpt(mods: Modifiers): Modifiers =
            " AccessQualifier ::= \"[\" (id | this) \"]\""
            if (`in`.token == LBRACKET):
                if (mods.`is`(Local) or mods.hasPrivateWithin): syntaxError(DuplicatePrivateProtectedQualifier())
                startOffset = `in`.offset

                mods1 =
                    inBrackets:
                        if `in`.token == THIS:
                            `in`.nextToken()
                            mods | Local
                        else: mods.withPrivateWithin(ident().toTypeName)

                if mods1.`is`(Local):
                    span = Span(startOffset, `in`.lastOffset)
                    p = if mods1.`is`(Private): "private" else: "protected"
                    report.errorOrMigrationWarning(
                        em"Ignoring [this] qualifier.\n                  |The syntax `{p}[this]` will be deprecated in the future; just write `{p}` instead.\n                  |See: https://docs.scala-lang.org/scala3/reference/dropped-features/this-qualifier.html{rewriteNotice(`3.4-migration`)}",
                        `in`.sourcePos().withSpan(span),
                        MigrationVersion.RemoveThisQualifier
                    )
                    if MigrationVersion.RemoveThisQualifier.needsPatch: patch(source, span, "")
                mods1
            else: mods

        open def modifiers(allowed: BitSet = modifierTokens, start: Modifiers = Modifiers()): Modifiers =
            """ {Annotation} {Modifier}
                Modifiers      ::= {Modifier}
                LocalModifiers ::= {LocalModifier}
                AccessModifier ::= (private | protected) [AccessQualifier]
                Modifier       ::= LocalModifier
                                |  AccessModifier
                                |  override
                                |  opaque
                LocalModifier  ::= abstract | final | sealed | open | implicit | lazy | erased |
                                   inline | transparent | infix |
                                   mut                              -- under captureChecking
            """
            @tailrec def loop(mods: Modifiers): Modifiers =  # soft modifiers are admissible everywhere local modifiers are
                if allowed.contains(`in`.token) or `in`.isSoftModifier and localModifierTokens.subsetOf(allowed) and not `in`.lookahead.isColon:
                    isAccessMod = accessModifierTokens `contains` `in`.token
                    mods1 = addModifier(mods)
                    loop(if (isAccessMod): accessQualifierOpt(mods1) else: mods1)
                else if (`in`.isNewLine and (mods.hasFlags or mods.hasAnnotations)):
                    `in`.nextToken()
                    loop(mods)
                else: mods

            normalize(loop(start))

        open def wrapNew(tpt: Tree): Select = Select(New(tpt), nme.CONSTRUCTOR)
        """ Wrap annotation or constructor in New(...).<init>"""

        open def adjustStart(start: Offset)(tree: Tree): Tree =
            """ Adjust start of annotation or constructor to offset of preceding @ or new"""
            tree1 =
                match tree:
                case Apply(fn, args): cpy.Apply(tree)(adjustStart(start)(fn), args)
                case Select(qual, name): cpy.Select(tree)(adjustStart(start)(qual), name)
                case _: tree

            if (tree1.span.exists and start < tree1.span.start): tree1.withSpan(tree1.span.withStart(start))
            else: tree1

        open def annot(): Tree =
            """ Annotation        ::=  `@' SimpleType1 {ParArgumentExprs}"""
            adjustStart(accept(AT))(ensureApplied(parArgumentExprss(wrapNew(simpleType1()))))

        open def annotations(skipNewLines: Boolean = False): List[Tree] =
            if (skipNewLines): newLinesOptWhenFollowedBy(AT)
            if (`in`.token == AT): annot() :: annotations(skipNewLines) else: Nil

        open def annotsAsMods(skipNewLines: Boolean = False): Modifiers =
            Modifiers().withAnnotations(annotations(skipNewLines))

        open def defAnnotsMods(allowed: BitSet): Modifiers =
            modifiers(allowed, annotsAsMods(skipNewLines = True))

        #[ -------- PARAMETERS ------------------------------------------- ]#

        open def typeOrTermParamClauses(paramOwner: ParamOwner, numLeadParams: Int = 0): List[List[TypeDef] | List[ValDef]] =
            """ DefParamClauses       ::= DefParamClause { DefParamClause }  -- and two DefTypeParamClause cannot be adjacent
                DefParamClause        ::= DefTypeParamClause
                                        | DefTermParamClause
                                        | UsingParamClause
            """
            def recur(numLeadParams: Int, firstClause: Boolean, prevIsTypeClause: Boolean): List[List[TypeDef] | List[ValDef]] =
                newLineOptWhenFollowedBy(LPAREN)
                newLineOptWhenFollowedBy(LBRACKET)
                if `in`.token == LPAREN:
                    paramsStart = `in`.offset
                    params = termParamClause(paramOwner, numLeadParams, firstClause)
                    lastClause = params.nonEmpty and params.head.mods.flags.`is`(Implicit)
                    params :: (if lastClause: Nil else: recur(numLeadParams + params.length, firstClause = False, prevIsTypeClause = False))
                else if `in`.token == LBRACKET:
                    if prevIsTypeClause:
                        syntaxError(
                            em"Type parameter lists must be separated by a term or using parameter list",
                            `in`.offset
                        )
                    typeParamClause(paramOwner) :: recur(numLeadParams, firstClause, prevIsTypeClause = True)
                else: Nil
            end recur

            recur(numLeadParams, firstClause = True, prevIsTypeClause = False)
        end typeOrTermParamClauses

        open def typeParamClause(paramOwner: ParamOwner): List[TypeDef] =
            """ ClsTypeParamClause::=  ‘[’ ClsTypeParam {‘,’ ClsTypeParam} ‘]’
                ClsTypeParam      ::=   {Annotation} [‘+’ | ‘-’]
                                        id [HkTypeParamClause] TypeAndCtxBounds
                                    |   {Annotation} [‘+’ | ‘-’] id `^` TypeAndCtxBounds   -- under captureChecking

                DefTypeParamClause::=  ‘[’ DefTypeParam {‘,’ DefTypeParam} ‘]’
                DefTypeParam      ::=   {Annotation}
                                        id [HkTypeParamClause] TypeAndCtxBounds
                                    |   {Annotation} id `^` TypeAndCtxBounds               -- under captureChecking

                TypTypeParamClause::=  ‘[’ TypTypeParam {‘,’ TypTypeParam} ‘]’
                TypTypeParam      ::=   {Annotation}
                                        (id | ‘_’) [HkTypeParamClause] TypeAndCtxBounds
                                    |   {Annotation} (id | ‘_’) `^` TypeAndCtxBounds       -- under captureChecking

                HkTypeParamClause ::=  ‘[’ HkTypeParam {‘,’ HkTypeParam} ‘]’
                HkTypeParam       ::=   {Annotation} [‘+’ | ‘-’]
                                        (id | ‘_’) [HkTypePamClause] TypeBounds
                                    |   {Annotation} [‘+’ | ‘-’] (id | ‘_’) `^` TypeBounds -- under captureChecking
            """
            inBracketsWithCommas:
                def checkVarianceOK(): Boolean =
                    ok = paramOwner.acceptsVariance
                    if not ok: syntaxError(em"no `+/-` variance annotation allowed here")
                    `in`.nextToken()
                    ok

                def typeParam(): TypeDef =
                    start = `in`.offset
                    var mods := annotsAsMods() | Param
                    if paramOwner.isClass: mods |= PrivateLocal
                    if isIdent(nme.raw.PLUS) and checkVarianceOK(): mods |= Covariant
                    else if isIdent(nme.raw.MINUS) and checkVarianceOK(): mods |= Contravariant
                    atSpan(start, nameStart):
                        name =
                            if paramOwner.acceptsWildcard and `in`.token == USCORE:
                                `in`.nextToken()
                                WildcardParamName.fresh().toTypeName
                            else: ident().toTypeName

                        isCap = gobbleHat()
                        hkparams = typeParamClauseOpt(ParamOwner.Hk)

                        bounds =
                            match typeAndCtxBounds(name):
                            case (bounds: TypeBoundsTree): bounds
                            case (bounds: ContextBounds) if paramOwner.acceptsCtxBounds: bounds
                            case ContextBounds(bounds, cxBounds):
                                for cbound in cxBounds: report.error(IllegalContextBounds(), cbound.srcPos)
                                bounds

                        res = TypeDef(name, lambdaAbstract(hkparams, bounds)).withMods(mods)
                        if isCap:
                            res.pushAttachment(CaptureVar, ())
                            # putting the attachment here as well makes post-processing in the typer easier
                            bounds.pushAttachment(CaptureVar, ())
                        res

                commaSeparated(() => typeParam())

        open def typeParamClauseOpt(paramOwner: ParamOwner): List[TypeDef] =
            if (`in`.token == LBRACKET): typeParamClause(paramOwner) else: Nil

        open def contextTypes(paramOwner: ParamOwner, numLeadParams: Int, impliedMods: Modifiers): List[ValDef] =
            """ ContextTypes   ::=  FunArgType {‘,’ FunArgType}"""
            typesToParams(
                commaSeparated(() => paramTypeOf(() => toplevelTyp())),
                paramOwner,
                numLeadParams,
                impliedMods
            )

        open def typesToParams(tps: List[Tree], paramOwner: ParamOwner, numLeadParams: Int, impliedMods: Modifiers): List[ValDef] =
            var counter := numLeadParams

            def nextIdx =
                counter += 1
                counter

            paramFlags = if paramOwner.isClass: LocalParamAccessor else: Param
            tps.map(makeSyntheticParameter(nextIdx, _, paramFlags | Synthetic | impliedMods.flags))

        open def termParamClause(paramOwner: ParamOwner, numLeadParams: Int, #[ number of parameters preceding this clause ]# firstClause: Boolean = False, #[ clause is the first in regular list of clauses ]# initialMods: Modifiers = EmptyModifiers): List[ValDef] =
            """ ClsTermParamClause    ::=  ‘(’ ClsParams ‘)’ | UsingClsTermParamClause
                UsingClsTermParamClause::= ‘(’ ‘using’ [‘erased’] (ClsParams | ContextTypes) ‘)’
                ClsParams         ::=  ClsParam {‘,’ ClsParam}
                ClsParam          ::=  {Annotation}
                                       [{Modifier} (‘val’ | ‘var’)] Param
                ConstrParamClause ::= DefTermParamClause
                                    | UsingParamClause

                DefTermParamClause::= [nl] ‘(’ [DefTermParams] ‘)’
                UsingParamClause  ::=  ‘(’ ‘using’ (DefTermParams | ContextTypes) ‘)’
                DefImplicitClause ::=  [nl] ‘(’ ‘implicit’ DefTermParams ‘)’
                DefTermParams     ::=  DefTermParam {‘,’ DefTermParam}
                DefTermParam      ::=  {Annotation} TermParamMods Param
                TermParamMods     ::=  [‘erased‘] [‘inline’] | [‘consume‘]

                Param             ::=  id `:' ParamType [`=' Expr]

                @return   the list of parameter definitions
            """
            var impliedMods: Modifiers := initialMods

            def addParamMod(mod: () => Mod) =
                impliedMods := addMod(impliedMods, atSpan(`in`.skipToken())(mod()))

            def paramModAdvice = "It is a keyword only at the beginning of a parameter clause."

            def paramMods() =
                if `in`.token == IMPLICIT:
                    report.errorOrMigrationWarning(
                        em"`implicit` parameters are no longer supported, use a `using` clause instead{rewriteNotice(`future-migration`)}",
                        `in`.sourcePos(),
                        MigrationVersion.Scala2Implicits
                    )
                    startImplicit = `in`.offset
                    addParamMod: () =>
                        if ctx.settings.YimplicitToGiven.value: patch(Span(`in`.lastOffset - 8, `in`.lastOffset), "using")
                        Mod.Implicit()
                    if MigrationVersion.Scala2Implicits.needsPatch:
                        patch(source, Span(startImplicit, `in`.lastOffset), "using")
                else if isIdent(nme.`using`):
                    if initialMods.`is`(Given):
                        syntaxError(em"`using` is already implied here, should not be given explicitly", `in`.offset)
                    addParamMod(() => Mod.Given())
                    if `in`.isColon:
                        syntaxErrorOrIncomplete:
                            ExpectedTokenButFoundSoftKeyword(IDENTIFIER, COLONop, nme.`using`, paramModAdvice)

            def param(): ValDef =
                start = `in`.offset
                var mods := impliedMods.withAnnotations(annotations())
                if isConsume or isErased: mods := addModifier(mods)
                if paramOwner.isClass:
                    mods := addFlag(modifiers(start = mods), ParamAccessor)
                    mods :=
                        if `in`.token == VAL:
                            `in`.nextToken()
                            mods
                        else if `in`.token == VAR:
                            mod = atSpan(`in`.skipToken())(Mod.Var())
                            addMod(mods, mod)
                        else:
                            if (not (mods.flags &~ (ParamAccessor | Inline | Erased | impliedMods.flags)).isEmpty):
                                syntaxError(em"`val` or `var` expected")
                            if firstClause and paramOwner == ParamOwner.CaseClass: mods else: mods | PrivateLocal
                else:
                    if (isIdent(nme.inline) and `in`.isSoftModifierInParamModifierPosition): mods := addModifier(mods)
                    mods |= Param
                atNameSpan(start):
                    name =
                        match ident():
                        case nme.`using` if not `in`.isColon:
                            msg =
                                ExpectedTokenButFoundSoftKeyword(
                                    expected = COLONop,
                                    found = `in`.token,
                                    nme.`using`,
                                    paramModAdvice
                                )

                            span = Span(`in`.offset, `in`.offset + (if `in`.name != None: `in`.name.nn.show.length else: 0))

                            pickOne =
                                if `in`.token == IDENTIFIER:
                                    while `in`.isSoftModifierInParamModifierPosition: ident()  # skip to intended name, discard mods
                                    ident()
                                else: nme.`using`

                            syntaxErrorOrIncomplete(msg, span)
                            pickOne
                        case name:
                            acceptColon()
                            name

                    if (`in`.token == ARROW and paramOwner.isClass and not mods.`is`(Local)):
                        syntaxError(VarValParametersMayNotBeCallByName(name, mods.`is`(Mutable)))
                    # needed?, it's checked later anyway
                    tpt = paramType()

                    default =
                        if (`in`.token == EQUALS):
                            `in`.nextToken()
                            subExpr()
                        else: EmptyTree

                    if (impliedMods.mods.nonEmpty): impliedMods := impliedMods.withMods(Nil)  # keep only flags, so that parameter positions don't overlap
                    ValDef(name, tpt, default).withMods(mods)

            def checkVarArgsRules(vparams: List[ValDef]): Unit =
                match vparams:
                case Nil: ()
                case vparam :: rest:
                    match vparam.tpt:
                    case PostfixOp(_, op) if op.name == tpnme.raw.STAR:
                        if vparam.mods.isOneOf(GivenOrImplicit):
                            syntaxError(VarArgsParamCannotBeGiven(vparam.mods.`is`(Given)), vparam.tpt.span)
                        if rest.nonEmpty: syntaxError(VarArgsParamMustComeLast(), vparam.tpt.span)
                    case _: ()
                    checkVarArgsRules(rest)

            # begin termParamClause
            inParensWithCommas:
                if `in`.token == RPAREN and paramOwner != ParamOwner.ExtensionPrefix and not impliedMods.`is`(Given):
                    if paramOwner.takesOnlyUsingClauses: syntaxError(em"`using` expected")
                    Nil
                else:
                    clause =
                        if paramOwner == ParamOwner.ExtensionPrefix and not isIdent(nme.`using`): param() :: Nil
                        else:
                            paramMods()
                            if paramOwner.takesOnlyUsingClauses and not impliedMods.`is`(Given):
                                syntaxError(em"`using` expected")
                            val (firstParamMod, paramsAreNamed) =
                                var mods := EmptyModifiers
                                if `in`.token != INTERPOLATIONID and `in`.lookahead.isColon: (mods, True)
                                else if isConsume: (mods, True)
                                else:
                                    if isErased: mods := addModifier(mods)

                                    paramsAreNamed =  # inline starts a name binding  # tracked starts a name binding under x.modularity
                                        not impliedMods.`is`(Given) or startParamTokens.contains(`in`.token)
                                        or isIdent and (`in`.name.nn == nme.inline or `in`.name.nn == nme.tracked and `in`.featureEnabled(Feature.modularity) or `in`.lookahead.isColon)
                                    # a following `:` starts a name binding

                                    if not paramsAreNamed and mods.`is`(Erased):
                                        report.error(em"Erased method parameter must be named", mods.mods.head.srcPos)
                                    (mods, paramsAreNamed)

                            params =
                                if paramsAreNamed: commaSeparated(() => param())
                                else: contextTypes(paramOwner, numLeadParams, impliedMods)

                            match params:
                            case Nil: Nil
                            case h :: t: h.withAddedFlags(firstParamMod.flags) :: t

                    checkVarArgsRules(clause)
                    clause

        open def termParamClauses(paramOwner: ParamOwner, numLeadParams: Int = 0): List[List[ValDef]] =
            """ ClsTermParamClauses   ::=  {ClsTermParamClause} [[nl] ‘(’ [‘implicit’] ClsParams ‘)’]
                ConstrParamClauses    ::=  ConstrParamClause {ConstrParamClause}

                @return  The parameter definitions
            """
            def recur(numLeadParams: Int, firstClause: Boolean): List[List[ValDef]] =
                newLineOptWhenFollowedBy(LPAREN)
                if `in`.token == LPAREN:
                    paramsStart = `in`.offset
                    params = termParamClause(paramOwner, numLeadParams, firstClause)
                    lastClause = params.nonEmpty and params.head.mods.flags.`is`(Implicit)
                    params :: (if lastClause: Nil else: recur(numLeadParams + params.length, firstClause = False))
                else: Nil
            end recur

            recur(numLeadParams, firstClause = True)
        end termParamClauses

        #[ -------- DEFS ------------------------------------------- ]#

        open def finalizeDef(md: MemberDef, mods: Modifiers, start: Int): md.ThisTree[Untyped] =
            def checkName(): Unit =
                def checkName(name: Name): Unit =  # warn a_: not ::
                    if not name.isEmpty and not Chars.isOperatorPart(name.firstCodePoint) and name.endsWith(":"):
                        report.warning(AmbiguousTemplateName(md), md.namePos)

                match md:
                case TypeDef(name, impl: Template) as md if impl.body.isEmpty and not md.isBackquoted:
                    checkName(name)
                case ModuleDef(name, impl) as md if impl.body.isEmpty and not md.isBackquoted: checkName(name)
                case _: ()

            checkName()
            md.withMods(mods).setComment(`in`.getDocComment(start))

        type ImportConstr = (Tree, List[ImportSelector]) => Tree

        open def importOrExportClause(leading: Token, mkTree: ImportConstr): List[Tree] =
            """ Import  ::= `import' ImportExpr {‘,’ ImportExpr}
                Export  ::= `export' ImportExpr {‘,’ ImportExpr}
            """
            offset = accept(leading)
            match commaSeparated(importExpr(leading, mkTree)):
            case t :: rest:
                # The first import should start at the start offset of the keyword.
                firstPos = if (t.span.exists): t.span.withStart(offset) else: Span(offset, `in`.lastOffset)
                t.withSpan(firstPos) :: rest
            case nil: nil

        open def exportClause() = importOrExportClause(EXPORT, Export(_, _))

        open def importClause(outermost: Boolean = False) =
            importOrExportClause(IMPORT, mkImport(outermost))

        open def mkImport(outermost: Boolean = False): ImportConstr =
            """ Create an import node and handle source version imports"""
            (tree, selectors) =>
                imp = Import(tree, selectors)
                match languageImport(tree):
                case Some(prefix):
                    `in`.languageImportContext := `in`.languageImportContext.importContext(imp, NoSymbol)
                    for case ImportSelector(Ident(imported) as id, EmptyTree, _) in selectors:
                        if Feature.handleGlobalLanguageImport(prefix, imported) and not outermost:
                            syntaxError(em"this language import is only allowed at the toplevel", id.span)
                        if allSourceVersionNames.contains(imported) and prefix.isEmpty:
                            if not outermost: syntaxError(em"source version import is only allowed at the toplevel", id.span)
                            else if ctx.compilationUnit.sourceVersion.isDefined:
                                syntaxError(em"duplicate source version import", id.span)
                            else if illegalSourceVersionNames.contains(imported):
                                candidate =
                                    nonMigration = imported.toString.replace("-migration", "")
                                    validSourceVersionNames.find(_.show == nonMigration)

                                baseMsg = em"`{imported}` is not a valid source version"

                                msg =
                                    match candidate:
                                    case Some(member): baseMsg.append(i", did you mean language.`{member}`?")
                                    case _: baseMsg

                                syntaxError(msg, id.span)
                            else: ctx.compilationUnit.sourceVersion := Some(SourceVersion.valueOf(imported.toString))
                case `None`: ()
                imp

        open def importExpr(leading: Token, mkTree: ImportConstr): () => Tree =
            """ ImportExpr       ::=  SimpleRef {‘.’ id} ‘.’ ImportSpec
                                   |  SimpleRef ‘as’ id
                ImportSpec       ::=  NamedSelector
                                   |  WildcardSelector
                                   | ‘{’ ImportSelectors ‘}’
                ImportSelectors  ::=  NamedSelector [‘,’ ImportSelectors]
                                   |  WildCardSelector {‘,’ WildCardSelector}
                NamedSelector    ::=  id [‘as’ (id | ‘_’)]
                WildCardSelector ::=  ‘*' | ‘given’ [InfixType]
            """
            def exprName =
                match (leading: @unchecked):
                case EXPORT: "export"
                case IMPORT: "import"

            def wildcardSelector() =
                """ ‘*' | ‘_'"""
                if `in`.token == USCORE:
                    report.errorOrMigrationWarning(
                        em"`_` is no longer supported for a wildcard {exprName}; use `*` instead{rewriteNotice(`future-migration`)}",
                        `in`.sourcePos(),
                        MigrationVersion.ImportWildcard
                    )
                    if MigrationVersion.ImportWildcard.needsPatch:
                        patch(source, Span(`in`.offset, `in`.offset + 1), "*")
                ImportSelector(atSpan(`in`.skipToken())(Ident(nme.WILDCARD)))

            def givenSelector() =
                """ 'given [InfixType]'"""
                ImportSelector(
                    atSpan(`in`.skipToken())(Ident(nme.EMPTY)),
                    bound = if canStartInfixTypeTokens.contains(`in`.token): rejectWildcardType(infixType()) else: EmptyTree
                )

            def namedSelector(`from`: Ident) =
                """ id [‘as’ (id | ‘_’)"""
                if `in`.token == ARROW or isIdent(nme.`as`):
                    if `in`.token == ARROW:
                        report.errorOrMigrationWarning(
                            em"The {exprName} renaming `a => b` is no longer supported ; use `a as b` instead{rewriteNotice(`future-migration`)}",
                            `in`.sourcePos(),
                            MigrationVersion.ImportRename
                        )
                        if MigrationVersion.ImportRename.needsPatch:
                            patch(
                                source,
                                Span(`in`.offset, `in`.offset + 2),
                                if testChar(`in`.offset - 1, c' ') and testChar(`in`.offset + 2, c' '): "as" else: " as "
                            )
                    atSpan(startOffset(`from`), `in`.skipToken()):
                        to = if `in`.token == USCORE: wildcardIdent() else: termIdent()
                        ImportSelector(`from`, if to.name == nme.ERROR: EmptyTree else: to)
                else: ImportSelector(`from`)

            def importSelector(idOK: Boolean): ImportSelector =
                atSpan(`in`.offset):
                    match `in`.token:
                    case USCORE: wildcardSelector()
                    case GIVEN: givenSelector()
                    case _:
                        if isIdent(nme.raw.STAR): wildcardSelector()
                        else:
                            if not idOK: syntaxError(em"named {exprName}s cannot follow wildcard {exprName}s")
                            namedSelector(termIdent())

            def importSelectors(): List[ImportSelector] =
                var idOK := True
                commaSeparated: () =>
                    isWildcard = `in`.token == USCORE or `in`.token == GIVEN or isIdent(nme.raw.STAR)
                    try: importSelector(idOK)
                    finally: idOK &= not isWildcard

            def importSelection(qual: Tree): Tree =
                if `in`.isIdent(nme.`as`) and qual.isInstanceOf[RefTree]:
                    match qual:
                    case Select(qual1, name):
                        val `from` = Ident(name).withSpan(Span(qual.span.point, qual.span.end, 0))
                        mkTree(qual1, namedSelector(`from`) :: Nil)
                    case (qual: Ident): mkTree(EmptyTree, namedSelector(qual) :: Nil)
                else:
                    accept(DOT)
                    match `in`.token:
                    case USCORE: mkTree(qual, wildcardSelector() :: Nil)
                    case GIVEN: mkTree(qual, givenSelector() :: Nil)
                    case LBRACE: mkTree(qual, inBraces(importSelectors()))
                    case _:
                        if isIdent(nme.raw.STAR): mkTree(qual, wildcardSelector() :: Nil)
                        else:
                            start = `in`.offset
                            name = ident()
                            if `in`.token == DOT: importSelection(atSpan(startOffset(qual), start)(Select(qual, name)))
                            else: mkTree(qual, namedSelector(atSpan(start)(Ident(name))) :: Nil)
            end importSelection

            () => atSpan(`in`.offset)(importSelection(simpleRef()))
        end importExpr

        open def defOrDcl(start: Int, mods: Modifiers): Tree =
            """ Def      ::= val PatDef
                           | var VarDef
                           | def DefDef
                           | type {nl} TypeDef
                           | TmplDef
                EnumCase ::= `case' (id ClassConstr [`extends' ConstrApps]] | ids)
            """
            match `in`.token:
            case VAL:
                `in`.nextToken()
                patDefOrDcl(start, mods)
            case VAR:
                mod = atSpan(`in`.skipToken())(Mod.Var())
                mod1 = addMod(mods, mod)
                patDefOrDcl(start, mod1)
            case DEF: defDefOrDcl(start, `in`.skipToken(mods))
            case TYPE: typeDefOrDcl(start, `in`.skipToken(mods))
            case CASE if inEnum: enumCase(start, mods)
            case _: tmplDef(start, mods)

        open def patDefOrDcl(start: Offset, mods: Modifiers): Tree =
            """ PatDef  ::=  ids [‘:’ Type] [‘=’ Expr]
                          |  Pattern2 [‘:’ Type] [‘=’ Expr]
                VarDef  ::=  PatDef
                          |  id {`,' id} `:' Type `=' `_' (deprecated in 3.x)
            """
            atSpan(start, nameStart):
                if `in`.token != USCORE and isKeyword(`in`.token):
                    syntaxError(ExpectedTokenButFound(IDENTIFIER, `in`.token), Span(`in`.offset))
                first = pattern2(Location.InPattern)

                var lhs :=
                    match first:
                    case (id: Ident) if `in`.token == COMMA:
                        `in`.nextToken()
                        id :: commaSeparated(() => termIdent())
                    case _: first :: Nil

                tpt = checkedAscription(first, inPattern = False)(typedOpt())

                rhs =
                    if tpt.isEmpty or `in`.token == EQUALS:
                        if tpt.isEmpty and `in`.token != EQUALS:
                            match lhs:
                            case Ident(name) :: Nil if name.endsWith(":"):
                                help = i"; identifier ends in colon, did you mean `{name.toSimpleName.dropRight(1)}`: in backticks?"
                                accept(EQUALS, help)
                            case _: accept(EQUALS)
                        else: accept(EQUALS)
                        rhsOffset = `in`.offset
                        match subExpr():
                        case Ident(name) as rhs0 if placeholderParams.nonEmpty and name == placeholderParams.head.name and not tpt.isEmpty and mods.`is`(Mutable) and lhs.forall(_.isInstanceOf[Ident]):
                            report.errorOrMigrationWarning(
                                em"`= _` has been deprecated; use `= uninitialized` instead.\n                        |`uninitialized` can be imported with `scala.compiletime.uninitialized`.{rewriteNotice(`3.4-migration`)}",
                                `in`.sourcePos(rhsOffset),
                                MigrationVersion.UninitializedVars
                            )
                            if MigrationVersion.UninitializedVars.needsPatch:
                                patch(source, Span(rhsOffset, rhsOffset + 1), "scala.compiletime.uninitialized")
                            placeholderParams := placeholderParams.tail
                            atSpan(rhs0.span)(Ident(nme.WILDCARD))
                        case rhs0: rhs0
                    else: EmptyTree

                match lhs:
                case IdPattern(id, t) :: Nil if t.isEmpty:
                    vdef = ValDef(id.name.asTermName, tpt, rhs)
                    if (isBackquoted(id)): vdef.pushAttachment(Backquoted, ())
                    finalizeDef(vdef, mods, start)
                case _:
                    def isAllIds =
                        lhs.forall:
                            case IdPattern(id, t): t.isEmpty
                            case _: False

                    rhs2 =
                        if rhs.isEmpty and not isAllIds:
                            start = `in`.lastOffset
                            syntaxError(ExpectedTokenButFound(EQUALS, `in`.token), Span(`in`.lastOffset))
                            errorTermTree(start)
                        else: rhs

                    PatDef(mods, lhs, tpt, rhs2)

        open def defDefOrDcl(start: Offset, mods: Modifiers, numLeadParams: Int = 0): DefDef =
            """ DefDef  ::=  DefSig [‘:’ Type] [‘=’ Expr]
                          |  this ConstrParamClauses [DefImplicitClause] `=' ConstrExpr
                DefSig  ::=  id [DefParamClauses] [DefImplicitClause]
            """
            atSpan(start, nameStart):
                def scala2ProcedureSyntax(resultTypeStr: String) =
                    def toInsert = if `in`.token == LBRACE: s"{resultTypeStr} =" else: ": Unit "  # trailing space ensures that `def f()def g()` works.
                    if migrateTo3:
                        report.errorOrMigrationWarning(
                            em"Procedure syntax no longer supported; `{toInsert}` should be inserted here{rewriteNotice()}",
                            `in`.sourcePos(),
                            MigrationVersion.Scala2to3
                        )
                        if MigrationVersion.Scala2to3.needsPatch: patch(source, Span(`in`.lastOffset), toInsert)
                        True
                    else: False

                if (`in`.token == THIS):
                    `in`.nextToken()
                    vparamss = termParamClauses(ParamOwner.Def, numLeadParams)
                    if (vparamss.isEmpty or vparamss.head.take(1).exists(_.mods.isOneOf(GivenOrImplicit))):
                        match `in`.token:
                        case LBRACKET: syntaxError(em"no type parameters allowed here")
                        case EOF: incompleteInputError(AuxConstructorNeedsNonImplicitParameter())
                        case _: syntaxError(AuxConstructorNeedsNonImplicitParameter(), nameStart)
                    if (migrateTo3): newLineOptWhenFollowedBy(LBRACE)

                    rhs =
                        if (not (`in`.token == LBRACE and scala2ProcedureSyntax(""))): accept(EQUALS)
                        atSpan(`in`.offset)(subPart(constrExpr))

                    makeConstructor(Nil, vparamss, rhs).withMods(mods).setComment(`in`.getDocComment(start))
                else:
                    mods1 = addFlag(mods, Method)
                    ident = termIdent()
                    var name := ident.name.asTermName

                    paramss =
                        if sourceVersion.enablesClauseInterleaving: typeOrTermParamClauses(ParamOwner.Def, numLeadParams)
                        else:
                            tparams = typeParamClauseOpt(ParamOwner.Def)
                            vparamss = termParamClauses(ParamOwner.Def, numLeadParams)
                            joinParams(tparams, vparamss)

                    var tpt := fromWithinReturnType(typedOpt())
                    if (migrateTo3): newLineOptWhenFollowedBy(LBRACE)

                    rhs =
                        if `in`.token == EQUALS:
                            `in`.nextToken()
                            subExpr()
                        else if not tpt.isEmpty: EmptyTree
                        else if scala2ProcedureSyntax(": Unit"):
                            tpt := scalaUnit
                            if (`in`.token == LBRACE): expr() else: EmptyTree
                        else if `in`.token == IDENTIFIER and paramss.isEmpty and name.endsWith(":"):
                            help = i"; identifier ends in colon, did you mean `{name.toSimpleName.dropRight(1)}`: in backticks?"
                            accept(EQUALS, help)
                            EmptyTree
                        else:
                            if (not isExprIntro): syntaxErrorOrIncomplete(MissingReturnType(), `in`.lastOffset)
                            accept(EQUALS)
                            expr()

                    ddef = DefDef(name, paramss, tpt, rhs)
                    if (isBackquoted(ident)): ddef.pushAttachment(Backquoted, ())
                    finalizeDef(ddef, mods1, start)

        open val constrExpr: () => Tree =
            """ ConstrExpr      ::=  SelfInvocation
                                  |  `{' SelfInvocation {semi BlockStat} `}'
            """
            () =>
                if `in`.isNestedStart:
                    atSpan(`in`.offset):
                        inBracesOrIndented:
                            stats =
                                selfInvocation() :: local:
                                    if (isStatSep):
                                        `in`.nextToken()
                                        blockStatSeq()
                                    else: Nil

                            Block(stats, syntheticUnitLiteral)
                else: Block(selfInvocation() :: Nil, syntheticUnitLiteral)

        open def selfInvocation(): Tree =
            """ SelfInvocation  ::= this ArgumentExprs {ArgumentExprs}"""
            atSpan(accept(THIS)):
                argumentStart()
                argumentExprss(mkApply(Ident(nme.CONSTRUCTOR), argumentExprs()))

        open def typeDefOrDcl(start: Offset, mods: Modifiers): Tree =
            """ TypeDef    ::=  id [HkTypeParamClause] {FunParamClause} TypeAndCtxBounds [‘=’ TypeDefRHS ]
                             |  id `^` TypeAndCtxBounds [‘=’ TypeDefRHS ] -- under captureChecking
                TypeDefRHS ::= Type
                             | CaptureSet -- under captureChecking
            """
            def typeDefRHS(): Tree =
                if Feature.ccEnabled and `in`.token == LBRACE and not isDclIntroNext: concreteCapsType(captureSet())
                else: toplevelTyp()

            newLinesOpt()
            atSpan(start, nameStart):
                nameIdent = typeIdent()
                isCapDef = gobbleHat()
                tname = nameIdent.name.asTypeName
                tparams = typeParamClauseOpt(ParamOwner.Hk)
                vparamss = funParamClauses()

                def makeTypeDef(rhs: Tree): Tree =
                    rhs1 = lambdaAbstractAll(tparams :: vparamss, rhs)
                    tdef = TypeDef(nameIdent.name.toTypeName, rhs1)
                    if nameIdent.isBackquoted: tdef.pushAttachment(Backquoted, ())
                    if isCapDef:
                        tdef.pushAttachment(CaptureVar, ())
                        # putting the attachment here as well makes post-processing in the typer easier
                        rhs.pushAttachment(CaptureVar, ())
                    finalizeDef(tdef, mods, start)

                match `in`.token:
                case EQUALS:
                    `in`.nextToken()
                    makeTypeDef(typeDefRHS())
                case SUBTYPE | SUPERTYPE:
                    match typeAndCtxBounds(tname):
                    case (bounds: TypeBoundsTree) if `in`.token == EQUALS:
                        eqOffset = `in`.skipToken()
                        var rhs := typeDefRHS()
                        match rhs:
                        case (mtt: MatchTypeTree):
                            match bounds:
                            case TypeBoundsTree(EmptyTree, upper, _): rhs := MatchTypeTree(upper, mtt.selector, mtt.cases)
                            case _: syntaxError(em"cannot combine lower bound and match type alias", eqOffset)
                        case _:
                            if mods.`is`(Opaque): rhs := TypeBoundsTree(bounds.lo, bounds.hi, rhs)
                            else: syntaxError(em"cannot combine bound and alias", eqOffset)
                        makeTypeDef(rhs)
                    case bounds: makeTypeDef(bounds)
                case SEMI | NEWLINE | NEWLINES | COMMA | RBRACE | OUTDENT | EOF:
                    makeTypeDef(typeAndCtxBounds(tname))
                case _ if (staged & StageKind.QuotedPattern) != 0 or (sourceVersion.enablesNewGivens and `in`.isColon and not mods.`is`(Opaque)):
                    makeTypeDef(typeAndCtxBounds(tname))
                case _:
                    syntaxErrorOrIncomplete(ExpectedTypeBoundOrEquals(`in`.token))
                    return EmptyTree  # return to avoid setting the span to EmptyTree

        private def concreteCapsType(refs: List[Tree]): Tree =
            makeRetaining(Select(scalaDot(nme.caps), tpnme.CapSet), refs, tpnme.retains)

        open def tmplDef(start: Int, mods: Modifiers): Tree =
            """ TmplDef ::=  ([‘case’] ‘class’ | ‘trait’) ClassDef
                          |  [‘case’] ‘object’ ObjectDef
                          |  ‘enum’ EnumDef
                          |  ‘given’ GivenDef
            """
            match `in`.token:
            case TRAIT: classDef(start, `in`.skipToken(addFlag(mods, Trait)))
            case CLASS: classDef(start, `in`.skipToken(mods))
            case CASECLASS: classDef(start, `in`.skipToken(mods | Case))
            case OBJECT: objectDef(start, `in`.skipToken(mods | Module))
            case CASEOBJECT: objectDef(start, `in`.skipToken(mods | Case | Module))
            case ENUM: enumDef(start, `in`.skipToken(mods | Enum))
            case GIVEN: givenDef(start, mods, atSpan(`in`.skipToken())(Mod.Given()))
            case _:
                start = `in`.lastOffset
                syntaxErrorOrIncomplete(ExpectedStartOfTopLevelDefinition())
                match mods.annotations:
                case head :: Nil: head
                case Nil: EmptyTree
                case all: Block(all, errorTermTree(start))

        open def classDef(start: Offset, mods: Modifiers): TypeDef =
            """ ClassDef ::= id ClassConstr TemplateOpt"""
            td =
                atNameSpan(start):
                    name = ident().toTypeName
                    constr = classConstr(if mods.`is`(Case): ParamOwner.CaseClass else: ParamOwner.Class)
                    templ = templateOpt(constr)
                    TypeDef(name, templ)

            finalizeDef(td, mods, start)

        open def classConstr(paramOwner: ParamOwner): DefDef =
            """ ClassConstr ::= [ClsTypeParamClause] [ConstrMods] ClsTermParamClauses"""
            atSpan(`in`.lastOffset):
                tparams = typeParamClauseOpt(paramOwner)
                cmods = fromWithinClassConstr(constrModsOpt())
                vparamss = termParamClauses(paramOwner)
                makeConstructor(tparams, vparamss).withMods(cmods)

        open def constrModsOpt(): Modifiers =
            """ ConstrMods        ::=  {Annotation} [AccessModifier]"""
            modifiers(accessModifierTokens, annotsAsMods())

        open def objectDef(start: Offset, mods: Modifiers): ModuleDef =
            """ ObjectDef       ::= id TemplateOpt"""
            md =
                atNameSpan(start):
                    nameIdent = termIdent()
                    templ = templateOpt(emptyConstructor)
                    ModuleDef(nameIdent.name.asTermName, templ)

            finalizeDef(md, mods, start)

        # We allow `infix` and `into` on `enum` definitions.
        # Syntax rules disallow these soft infix modifiers on `case`s.
        @tu private lazy val allowedForEnum = AccessFlags | Enum | Infix | Into

        private def checkEnumModifiers(mods: Modifiers, caseStr: String): Modifiers =
            flags = mods.flags
            var flags1 := flags
            for mod in mods.mods:
                if not mod.flags.isOneOf(allowedForEnum):
                    syntaxError(em"This modifier is not allowed on an enum{caseStr}", mod.span)
                    flags1 := flags1 &~ mod.flags
            if flags1 != flags: mods.withFlags(flags1) else: mods

        open def enumDef(start: Offset, mods: Modifiers): TypeDef =
            """  EnumDef ::=  id ClassConstr InheritClauses EnumBody"""
            atNameSpan(start):
                mods1 = checkEnumModifiers(mods, "")
                modulName = ident()
                clsName = modulName.toTypeName
                constr = classConstr(ParamOwner.Class)
                templ = template(constr, isEnum = True)
                finalizeDef(TypeDef(clsName, templ), mods1, start)

        open def enumCase(start: Offset, mods: Modifiers): DefTree =
            """ EnumCase = `case' (id ClassConstr [`extends' ConstrApps] | ids)"""
            mods1 = checkEnumModifiers(mods, " case") | EnumCase
            accept(CASE)
            atSpan(start, nameStart):
                id = termIdent()
                if (`in`.token == COMMA):
                    `in`.nextToken()
                    ids = commaSeparated(() => termIdent())
                    if ctx.settings.Whas.enumCommentDiscard:
                        `in`.getDocComment(start).foreach: comm =>
                            warning(
                                em"Ambiguous Scaladoc comment on multiple cases is ignored.\n                     |Remove the comment or make separate cases to add Scaladoc comments to each of them.",
                                comm.span.start
                            )
                    PatDef(mods1, id :: ids, TypeTree(), EmptyTree)
                else:
                    caseDef =
                        if (`in`.token == LBRACKET or `in`.token == LPAREN or `in`.token == AT or isModifier):
                            clsName = id.name.toTypeName
                            constr = classConstr(ParamOwner.CaseClass)
                            TypeDef(clsName, caseTemplate(constr))
                        else: ModuleDef(id.name.toTermName, caseTemplate(emptyConstructor))

                    finalizeDef(caseDef, mods1, start)

        open def caseTemplate(constr: DefDef): Template =
            """ [`extends' ConstrApps]"""
            parents =
                if (`in`.token == EXTENDS):
                    `in`.nextToken()
                    constrApps()
                else: Nil

            Template(constr, parents, Nil, EmptyValDef, Nil)

        open def checkExtensionMethod(tparams: List[Tree], vparamss: List[List[Tree]], stat: Tree): Unit =
            match stat:
            case (stat: DefDef):
                if stat.mods.`is`(ExtensionMethod) and vparamss.nonEmpty:
                    syntaxError(
                        em"no extension method allowed here since leading parameter was already given",
                        stat.span
                    )
                else if not stat.mods.`is`(ExtensionMethod) and vparamss.isEmpty:
                    syntaxError(em"an extension method is required here", stat.span)
                else if tparams.nonEmpty and stat.leadingTypeParams.nonEmpty:
                    syntaxError(
                        em"extension method cannot have type parameters since some were already given previously",
                        stat.leadingTypeParams.head.span
                    )
                else if stat.rhs.isEmpty: syntaxError(em"extension method cannot be abstract", stat.span)
            case EmptyTree: ()
            case stat: syntaxError(em"extension clause can only define methods", stat.span)

        open def givenDef(start: Offset, mods: Modifiers, givenMod: Mod) =
            """ GivenDef           ::=  OldGivenDef | NewGivenDef
                OldGivenDef        ::=  [OldGivenSig] (GivenType [‘=’ Expr] | StructuralInstance)
                OldGivenSig        ::=  [id] [DefTypeParamClause] {UsingParamClauses} ‘:’
                StructuralInstance ::=  ConstrApp {‘with’ ConstrApp} [‘with’ WithTemplateBody]

                NewGivenDef        ::=  [id ':'] GivenSig
                GivenSig           ::=  GivenImpl
                                    |   '(' ')' '=>' GivenImpl
                                    |   GivenConditional '=>' GivenSig
                GivenImpl          ::=  GivenType ([‘=’ Expr] | TemplateBody)
                                    |   ConstrApps TemplateBody
                GivenConditional   ::=  DefTypeParamClause
                                    |   DefTermParamClause
                                    |   '(' FunArgTypes ')'
                                    |   GivenType
                GivenType          ::=  AnnotType1 {id [nl] AnnotType1}
            """
            atSpan(start, nameStart):
                var mods1 := addMod(mods, givenMod)
                nameStart = `in`.offset
                var newSyntaxAllowed := sourceVersion.enablesNewGivens
                hasEmbeddedColon = not `in`.isColon and followingIsGivenDefWithColon()
                name = if isIdent and hasEmbeddedColon: ident() else: EmptyTermName

                def implemented(): List[Tree] =
                    if isSimpleLiteral: rejectWildcardType(annotType()) :: Nil
                    else:
                        match constrApp():
                        case (parent: Apply): parent :: moreConstrApps()
                        case parent if `in`.isIdent and newSyntaxAllowed: infixTypeRest()(parent, _ => annotType1()) :: Nil
                        case parent: parent :: moreConstrApps()

                # The term parameters and parent references */
                def newTermParamssAndParents(numLeadParams: Int): (List[List[ValDef]], List[Tree]) =
                    if `in`.token == LPAREN and followingIsArrow():
                        params =
                            if `in`.lookahead.token == RPAREN and numLeadParams == 0:
                                `in`.nextToken()
                                `in`.nextToken()
                                Nil
                            else:
                                termParamClause(ParamOwner.Given, numLeadParams, firstClause = True, initialMods = Modifiers(Given))

                        accept(ARROW)
                        if params.isEmpty: (params :: Nil, implemented())
                        else:
                            val (paramss, parents) = newTermParamssAndParents(numLeadParams + params.length)
                            (params :: paramss, parents)
                    else:
                        parents = implemented()
                        if `in`.token == ARROW and parents.length == 1 and parents.head.isType:
                            `in`.nextToken()
                            val (paramss, parents1) = newTermParamssAndParents(numLeadParams + parents.length)
                            (typesToParams(parents, ParamOwner.Given, numLeadParams, Modifiers(Given)) :: paramss, parents1)
                        else: (Nil, parents)

                def newSignature(): (List[TypeDef], (List[List[ValDef]], List[Tree])) =
                    """ Type parameters, term parameters and parent clauses"""
                    tparams =
                        if `in`.token == LBRACKET:
                            try: typeParamClause(ParamOwner.Given)
                            finally: accept(ARROW)
                        else: Nil

                    (tparams, newTermParamssAndParents(numLeadParams = 0))

                def moreConstrApps() =
                    if newSyntaxAllowed and `in`.token == COMMA:
                        `in`.nextToken()
                        constrApps()
                    else: #[ need to be careful with last `with` ]# withConstrApps()

                # Adjust parameter modifiers so that they are now parameters of a method
                # (originally, we created class parameters)
                # TODO: syntax.md should be adjusted to reflect the difference that
                # parameters of an alias given cannot be vals.
                def adjustDefParams(paramss: List[ParamClause]): List[ParamClause] =
                    paramss.nestedMap: param =>
                        if not param.mods.isAllOf(PrivateLocal):
                            syntaxError(em"method parameter {param.name} may not be a `val`", param.span)
                        param.withMods(param.mods &~ (AccessFlags | ParamAccessor | Mutable) | Param)
                    .asInstanceOf[List[ParamClause]]

                gdef =
                    val (tparams, (vparamss0, parents)) =
                        if `in`.isColon and not name.isEmpty:
                            `in`.nextToken()
                            newSignature()
                        else if hasEmbeddedColon:
                            report.errorOrMigrationWarning(
                                em"This old given syntax is no longer supported; use `=>` instead of `:`",
                                `in`.sourcePos(),
                                MigrationVersion.GivenSyntax
                            )
                            newSyntaxAllowed := False
                            tparamsOld = typeParamClauseOpt(ParamOwner.Given)
                            newLineOpt()

                            vparamssOld =
                                if `in`.token == LPAREN and (`in`.lookahead.isIdent(nme.`using`) or name != EmptyTermName):
                                    termParamClauses(ParamOwner.Given)
                                else: Nil

                            acceptColon()
                            (tparamsOld, (vparamssOld, implemented()))
                        else: newSignature()
                    hasParams = tparams.nonEmpty or vparamss0.nonEmpty

                    vparamss =
                        match vparamss0:
                        case Nil :: Nil: Nil
                        case _: vparamss0

                    parentsIsType = parents.length == 1 and parents.head.isType
                    if `in`.token == EQUALS and parentsIsType:
                        # given alias
                        accept(EQUALS)
                        mods1 |= Final
                        if not hasParams and not mods.`is`(Inline):
                            if not mods.`is`(Erased): mods1 |= Lazy
                            ValDef(name, parents.head, subExpr())
                        else: DefDef(name, adjustDefParams(joinParams(tparams, vparamss)), parents.head, subExpr())
                    else if (isStatSep or isStatSeqEnd) and parentsIsType and not (name.isEmpty and newSyntaxAllowed):
                        # under new syntax, anonymous givens are translated to concrete classes,
                        # so it's treated as a structural instance.

                        # old-style abstract given
                        if name.isEmpty:
                            syntaxError(
                                em"Anonymous given cannot be abstract, or maybe you want to define a concrete given and are missing a `()` argument?",
                                `in`.lastOffset
                            )
                        if newSyntaxAllowed:
                            report.errorOrMigrationWarning(
                                em"This defines an abstract given, which is no longer supported. Use a `deferred` given instead.\n                  |Or, if you intend to define a concrete given, follow the type with `()` arguments.",
                                `in`.sourcePos(`in`.lastOffset),
                                MigrationVersion.GivenSyntax
                            )
                        DefDef(name, adjustDefParams(joinParams(tparams, vparamss)), parents.head, EmptyTree)
                    else:
                        # structural instance
                        vparamss1 =
                            vparamss.nestedMap: vparam =>
                                if vparam.mods.`is`(Private): vparam.withMods(vparam.mods &~ PrivateLocal | Protected) else: vparam

                        constr = makeConstructor(tparams, vparamss1)

                        # if new syntax is still allowed and there are parameters, they must be new style conditions,
                        # so old with-style syntax would not be allowed.
                        templ =
                            if isStatSep or isStatSeqEnd: Template(constr, parents, Nil, EmptyValDef, Nil)
                            else if not newSyntaxAllowed or `in`.token == WITH and tparams.isEmpty and vparamss.isEmpty:
                                withTemplate(constr, parents)
                            else:
                                possibleTemplateStart()
                                templateBodyOpt(constr, parents, Nil)

                        if not hasParams and not mods.`is`(Inline): ModuleDef(name, templ)
                        else: TypeDef(name.toTypeName, templ)
                end gdef

                finalizeDef(gdef, mods1, start)

        open def `extension`(): ExtMethods =
            """ Extension  ::=  ‘extension’ [DefTypeParamClause] {UsingParamClause} ‘(’ DefTermParam ‘)’
                                {UsingParamClause} ExtMethods
            """
            start = `in`.skipToken()
            tparams = typeParamClauseOpt(ParamOwner.ExtensionPrefix)
            leadParamss = ListBuffer[List[ValDef]]()
            def numLeadParams = leadParamss.map(_.length).sum
            while:
                extParams = termParamClause(ParamOwner.ExtensionPrefix, numLeadParams)
                leadParamss += extParams
                isUsingClause(extParams)
            : ()
            # Empty parameter clauses are filtered out. They are already reported as syntax errors and are not
            # allowed here.
            extFollowParams = termParamClauses(ParamOwner.ExtensionFollow, numLeadParams).filterNot(_.isEmpty)
            leadParamss ++= extFollowParams
            if `in`.isColon:
                syntaxError(em"no `:` expected here")
                `in`.nextToken()

            val methods: List[Tree] =
                if `in`.token == EXPORT: exportClause()
                else if isDefIntro(modifierTokens): extMethod(numLeadParams) :: Nil
                else:
                    `in`.observeIndented()
                    newLineOptWhenFollowedBy(LBRACE)
                    if `in`.isNestedStart: inDefScopeBraces(extMethods(numLeadParams))
                    else:
                        syntaxErrorOrIncomplete(em"Extension without extension methods")
                        Nil

            result = atSpan(start)(ExtMethods(joinParams(tparams, leadParamss.toList), methods))
            comment = `in`.getDocComment(start)
            if comment.isDefined:
                for case (meth: DefDef) in methods: if not meth.rawComment.isDefined: meth.setComment(comment)
            result
        end `extension`

        open def extMethod(numLeadParams: Int): DefDef =
            """  ExtMethod  ::=  {Annotation [nl]} {Modifier} ‘def’ DefDef
                              |  Export
            """
            start = `in`.offset
            mods = defAnnotsMods(modifierTokens)
            accept(DEF)
            defDefOrDcl(start, mods, numLeadParams)

        open def extMethods(numLeadParams: Int): List[Tree] =
            """ ExtMethods ::=  ExtMethod | [nl] ‘{’ ExtMethod {semi ExtMethod ‘}’"""
            checkNoEscapingPlaceholders:
                meths = new ListBuffer[Tree]
                while:
                    start = `in`.offset
                    mods = defAnnotsMods(modifierTokens)
                    match `in`.token:
                    case IMPORT:
                        syntaxError(em"imports are not allowed inside extensions")
                        meths ++= importClause()
                    case EXPORT: meths ++= exportClause()
                    case VAL:
                        accept(VAL)
                        tree = patDefOrDcl(start, mods)
                        meths += tree
                        syntaxError(em"values are not allowed inside extensions", tree.span)
                    case VAR:
                        accept(VAR)
                        tree = patDefOrDcl(start, mods)  # we don't set the Var modifier here (we don't care)
                        meths += tree
                        syntaxError(em"values are not allowed inside extensions", tree.span)
                    case DEF:
                        accept(DEF)
                        meths += defDefOrDcl(start, mods, numLeadParams)
                    case TYPE:
                        tree = typeDefOrDcl(start, `in`.skipToken(mods))
                        meths += tree
                        syntaxError(em"types are not allowed inside extensions", tree.span)
                    case _: ()
                    `in`.token != EOF and statSepOrEnd(meths, what = "extension method")
                : ()
                if meths.isEmpty: syntaxErrorOrIncomplete(em"`def` expected")
                meths.toList

        #[ -------- TEMPLATES ------------------------------------------- ]#

        open val constrApp: () => Tree =
            """ ConstrApp  ::=  AnnotType1 {ParArgumentExprs}"""
            () =>
                t = rejectWildcardType(annotType1(), fallbackTree = Ident(tpnme.ERROR))
                # Using Ident(tpnme.ERROR) to avoid causing cascade errors on non-user-written code
                if `in`.token == LPAREN: parArgumentExprss(wrapNew(t)) else: t

        open def constrApps(exclude: Token = EMPTY): List[Tree] =
            """ ConstrApps  ::=  ConstrApp ({‘,’ ConstrApp} | {‘with’ ConstrApp})"""
            t = constrApp()

            ts =
                tok = `in`.token
                if (tok == WITH or tok == COMMA) and tok != exclude:
                    `in`.nextToken()
                    constrApps(exclude = if tok == WITH: COMMA else: WITH)
                else: Nil

            t :: ts

        open def withConstrApps(): List[Tree] =
            """ `{`with` ConstrApp} but no EOL allowed after `with`."""
            def isTemplateStart =
                la = `in`.lookahead
                la.isAfterLineEnd or la.token == LBRACE

            if `in`.token == WITH and not isTemplateStart:
                `in`.nextToken()
                constrApp() :: withConstrApps()
            else: Nil

        open def useRef(): UseRef =
            """ UseRef            ::=  CaptureRef [‘initially’]"""
            ref = captureRef()
            if isIdent(nme.initially): atSpan(`in`.skipToken())(UseRef(ref, initially = True))
            else: UseRef(ref, initially = False)

        open def template(constr: DefDef, isEnum: Boolean = False): Template =
            """ Template          ::=  InheritClauses [TemplateBody]
                InheritClauses    ::=  [‘extends’ ConstrApps]
                                       [‘derives’ QualId {‘,’ QualId}]
                                       [‘uses’ UseRef {‘,’ UseRef}]
            """
            parents =
                if (`in`.token == EXTENDS):
                    `in`.nextToken()
                    if (`in`.token == LBRACE or `in`.token == COLONeol):
                        report.errorOrMigrationWarning(
                            em"`extends` must be followed by at least one parent",
                            `in`.sourcePos(),
                            MigrationVersion.Scala2to3
                        )
                        Nil
                    else: constrApps()
                else: Nil

            newLinesOptWhenFollowedBy(nme.derives)

            derived =
                if isIdent(nme.derives):
                    `in`.nextToken()
                    commaSeparated(() => convertToTypeId(qualId()))
                else: Nil

            newLinesOptWhenFollowedBy(nme.`uses`)

            derivedAndUses =
                if isIdent(nme.`uses`):
                    `in`.nextToken()
                    derived ++ commaSeparated(useRef)
                else: derived

            possibleTemplateStart()
            if isEnum:
                val (_self_, stats) = withinEnum(templateBody(parents))
                Template(constr, parents, derivedAndUses, _self_, stats)
            else: templateBodyOpt(constr, parents, derivedAndUses)

        open def templateOpt(constr: DefDef): Template =
            """ TemplateOpt = [Template]"""
            newLinesOptWhenFollowedBy(nme.derives)
            if `in`.token == EXTENDS or isIdent(nme.derives) or isIdent(nme.`uses`): template(constr)
            else:
                possibleTemplateStart()
                if `in`.isNestedStart: template(constr)
                else:
                    checkNextNotIndented()
                    Template(constr, Nil, Nil, EmptyValDef, Nil)

        open def templateBodyOpt(constr: DefDef, parents: List[Tree], derived: List[Tree]): Template =
            """ TemplateBody ::=  [nl] `{' TemplateStatSeq `}'
                EnumBody     ::=  [nl] ‘{’ [SelfType] EnumStat {semi EnumStat} ‘}’
            """
            val (_self_, stats) =
                if `in`.isNestedStart: templateBody(parents)
                else:
                    checkNextNotIndented()
                    (EmptyValDef, Nil)
            Template(constr, parents, derived, _self_, stats)

        open def templateBody(parents: List[Tree], rewriteWithColon: Boolean = True): (ValDef, List[Tree]) =
            r = inDefScopeBraces(templateStatSeq(), rewriteWithColon)
            if `in`.token == WITH and parents.isEmpty:
                syntaxError(EarlyDefinitionsNotSupported())
                `in`.nextToken()
                template(emptyConstructor)
            r

        open def withTemplate(constr: DefDef, parents: List[Tree]): Template =
            """ with Template, with EOL <indent> interpreted"""
            report.errorOrMigrationWarning(
                em"Given member definitions starting with `with` are no longer supported; use `{{...}}` or `:` followed by newline instead",
                `in`.sourcePos(),
                MigrationVersion.GivenSyntax
            )
            accept(WITH)
            val (_self_, stats) = templateBody(parents, rewriteWithColon = False)
            Template(constr, parents, Nil, _self_, stats).withSpan:
                Span(constr.span.orElse(parents.head.span).start, `in`.lastOffset)

        #[ -------- STATSEQS ------------------------------------------- ]#

        open def makePackaging(start: Int, pkg: Tree, stats: List[Tree]): PackageDef =
            """ Create a tree representing a packaging"""
            match pkg:
            case (x: RefTree): atSpan(start, pointOffset(pkg))(PackageDef(x, stats))

        open def packaging(start: Int): Tree =
            """ Packaging ::= package QualId [nl] `{' TopStatSeq `}'"""
            pkg = qualId()
            possibleTemplateStart()
            if `in`.token != INDENT and `in`.token != LBRACE:
                prefix = "':' or "

                suffix =
                    "\nNested package statements that are not at the beginning of the file require braces or ':' with an indented body."

                syntaxErrorOrIncomplete(
                    ExpectedTokenButFound(LBRACE, `in`.token, prefix = prefix, suffix = suffix),
                    `in`.lastOffset
                )
            stats = inDefScopeBraces(topStatSeq(), rewriteWithColon = True)
            makePackaging(start, pkg, stats)

        open def topStatSeq(outermost: Boolean = False): List[Tree] =
            """ TopStatSeq ::= TopStat {semi TopStat}
                TopStat ::= Import
                          | Export
                          | Annotations Modifiers Def
                          | Packaging
                          | package object objectDef
                          | Extension
                          |
            """
            stats = new ListBuffer[Tree]
            while:
                var empty := False
                if (`in`.token == PACKAGE):
                    start = `in`.skipToken()
                    if (`in`.token == OBJECT):
                        `in`.nextToken()
                        stats += objectDef(start, Modifiers(Package))
                    else: stats += packaging(start)
                else if (`in`.token == IMPORT): stats ++= importClause(outermost)
                else if (`in`.token == EXPORT): stats ++= exportClause()
                else if isIdent(nme.`extension`) and followingIsExtension(): stats += `extension`()
                else if isDefIntro(modifierTokens): stats +++= defOrDcl(`in`.offset, defAnnotsMods(modifierTokens))
                else: empty := True
                statSepOrEnd(stats, noPrevStat = empty, "toplevel definition")
            : ()
            stats.toList

        open def selfType(): ValDef =
            """ SelfType ::=  id [‘:’ InfixType] ‘=>’
                          |  ‘this’ ‘:’ InfixType ‘=>’
            """
            if (`in`.isIdent or `in`.token == THIS) and (`in`.lookahead.isColon and followingIsSelfType() or `in`.lookahead.token == ARROW):
                atSpan(`in`.offset):
                    selfName =
                        if `in`.token == THIS:
                            `in`.nextToken()
                            nme.WILDCARD
                        else: ident()

                    selfTpt =
                        if `in`.isColon:
                            `in`.nextToken()
                            infixType()
                        else:
                            if selfName == nme.WILDCARD: accept(COLONfollow)
                            TypeTree()

                    if `in`.token == ARROW:
                        `in`.token := SELFARROW  # suppresses INDENT insertion after `=>`
                        `in`.nextToken()
                    else: syntaxError(em"`=>` expected after self type")
                    makeSelfDef(selfName, selfTpt)
            else: EmptyValDef

        open def templateStatSeq(): (ValDef, List[Tree]) =
            """ TemplateStatSeq  ::= [SelfType] TemplateStat {semi TemplateStat}
                TemplateStat     ::= Import
                                   | Export
                                   | Annotations Modifiers Def
                                   | Extension
                                   | Expr1
                                   |
                EnumStat         ::= TemplateStat
                                   | Annotations Modifiers EnumCase
            """
            checkNoEscapingPlaceholders:
                stats = new ListBuffer[Tree]
                _self_ = selfType()
                while:
                    var empty := False
                    if (`in`.token == IMPORT): stats ++= importClause()
                    else if (`in`.token == EXPORT): stats ++= exportClause()
                    else if isIdent(nme.`extension`) and followingIsExtension(): stats += `extension`()
                    else if (isDefIntro(modifierTokensOrCase)):
                        stats +++= defOrDcl(`in`.offset, defAnnotsMods(modifierTokens))
                    else if (isExprIntro): stats += expr1()
                    else: empty := True
                    statSepOrEnd(stats, noPrevStat = empty)
                : ()
                (_self_, if stats.isEmpty: List(EmptyTree) else: stats.toList)

        open def refineStatSeq(): List[Tree] =
            """ RefineStatSeq    ::=  RefineStat {semi RefineStat}
                RefineStat       ::=  ‘val’ VarDef
                                   |  ‘var’ VarDef
                                   |  ‘def’ DefDef
                                   |  ‘type’ {nl} TypeDef
                (in reality we admit class defs and vars and filter them out afterwards in `checkLegal`)
            """
            stats = new ListBuffer[Tree]

            def checkLegal(tree: Tree): List[Tree] =
                def ok = tree :: Nil

                def fail(msg: Message) =
                    syntaxError(msg, tree.span)
                    Nil

                match tree:
                case (tree: MemberDef) if not (tree.mods.flags & ModifierFlags).isEmpty and not tree.mods.isMutableVar:
                    #[ vars are OK, update defs are not ]# fail:
                        em"refinement cannot be {(tree.mods.flags & ModifierFlags).flagStrings().mkString("`", "`, `", "`")}"
                case (tree: DefDef) if tree.termParamss.nestedExists(not _.rhs.isEmpty):
                    fail(em"refinement cannot have default arguments")
                case (tree: ValOrDefDef):
                    if tree.rhs.isEmpty: ok else: fail(em"refinement cannot have a right-hand side")
                case (tree: TypeDef):
                    if not tree.isClassDef: ok else: fail(em"refinement cannot be a class or trait")
                case _: fail(em"this kind of definition cannot be a refinement")

            while:
                dclFound = isDclIntro
                if dclFound: stats ++= checkLegal(defOrDcl(`in`.offset, Modifiers()))
                var what := "declaration"
                if inFunReturnType: what += " (possible cause: missing `=` in front of current method body)"
                statSepOrEnd(stats, noPrevStat = not dclFound, what)
            : ()
            stats.toList

        open def localDef(start: Int, implicitMods: Modifiers = EmptyModifiers): Tree =
            var mods := defAnnotsMods(localModifierTokens)
            for imod in implicitMods.mods: mods := addMod(mods, imod)
            if (mods.`is`(Final)):
                # A final modifier means the local definition is "class-like".  // FIXME: Deal with modifiers separately

                # See test 17579. We allow `final` on `given` because these can be
                # translated to class definitions, for which `final` is allowed but
                # redundant--there is a separate warning for this.
                if isDclIntro and `in`.token != GIVEN: syntaxError(FinalLocalDef())
                tmplDef(start, mods)
            else: defOrDcl(start, mods)

        open def blockStatSeq(outermost: Boolean = False): List[Tree] =
            """ BlockStatSeq ::= { BlockStat semi } [Expr]
                BlockStat    ::= Import
                               | Annotations [implicit] [lazy] Def
                               | Annotations LocalModifiers TmplDef
                               | Extension
                               | Expr1
                               |
            """
            checkNoEscapingPlaceholders:
                stats = new ListBuffer[Tree]
                while:
                    var empty := False
                    if (`in`.token == IMPORT):
                        stats ++= importClause(outermost = outermost and ctx.mode.`is`(Mode.Interactive))
                    else if (isExprIntro): stats += expr(Location.InBlock)
                    else if `in`.token == IMPLICIT and not `in`.inModifierPosition():
                        report.errorOrMigrationWarning(
                            em"`implicit` lambdas are no longer supported, use a lambda with `?=>` instead",
                            `in`.sourcePos(),
                            MigrationVersion.Scala2Implicits
                        )
                        stats += closure(`in`.offset, Location.InBlock, modifiers(BitSet(IMPLICIT)))
                    else if isIdent(nme.`extension`) and followingIsExtension(): stats += `extension`()
                    else if isDefIntro(localModifierTokens, excludedSoftModifiers = if outermost and ctx.mode.`is`(Mode.Interactive): Set.empty else: Set(nme.opaque)):
                        stats +++= localDef(`in`.offset)
                    else: empty := True
                    # Allow opaque definitions at outermost level in REPL.
                    statSepOrEnd(stats, noPrevStat = empty, altEnd = CASE)
                : ()
                stats.toList

        open def compilationUnit(): Tree =
            """ CompilationUnit ::= {package QualId semi} TopStatSeq"""
            checkNoEscapingPlaceholders:
                def topstats(): List[Tree] =
                    ts = new ListBuffer[Tree]
                    while (`in`.token == SEMI): `in`.nextToken()
                    start = `in`.offset
                    if (`in`.token == PACKAGE):
                        `in`.nextToken()
                        if (`in`.token == OBJECT):
                            `in`.nextToken()
                            ts += objectDef(start, Modifiers(Package))
                            if (`in`.token != EOF):
                                statSepOrEnd(ts, what = "toplevel definition")
                                ts ++= topStatSeq()
                        else:
                            pkg = qualId()
                            var `continue` := False
                            possibleTemplateStart()
                            if `in`.token == EOF: ts += makePackaging(start, pkg, List())
                            else if `in`.isNestedStart:
                                ts += inDefScopeBraces(makePackaging(start, pkg, topStatSeq()), rewriteWithColon = True)
                                `continue` := True
                            else:
                                acceptStatSep()
                                ts += makePackaging(start, pkg, topstats())
                            if `continue`:
                                statSepOrEnd(ts, what = "toplevel definition")
                                ts ++= topStatSeq()
                    else: ts ++= topStatSeq(outermost = True)
                    ts.toList

                match topstats():
                case List(PackageDef(_, _) as stat): stat
                case Nil: EmptyTree  # without this case we'd get package defs without positions
                case stats: PackageDef(Ident(nme.EMPTY_PACKAGE), stats)

    open class OutlineParser(source: SourceFile)(using Context) extends Parser(source), OutlineParserCommon:
        """ OutlineParser parses top-level declarations in `source` to find declared classes, ignoring their bodies (which
            must only have balanced braces). This is used to map class names to defining sources.
        """
        open def skipBracesHook(): Option[Tree] =
            if (`in`.token == XMLSTART): Some(xmlLiteral()) else: `None`

        override open def blockExpr(): Tree =
            skipBraces()
            EmptyTree

        override open def templateBody(parents: List[Tree], rewriteWithColon: Boolean): (ValDef, List[Thicket]) =
            skipBraces()
            (EmptyValDef, List(EmptyTree))
