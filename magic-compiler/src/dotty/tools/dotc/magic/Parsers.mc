# package dotty.tools
# package dotc
# package magic
from scala.annotation import tailrec
from scala.collection.mutable import ListBuffer, ArrayBuffer
from scala.collection.immutable import BitSet
from .util import SourceFile
from .Tokens import *
from .Scanners import *
from .core import *
from .Flags import *
from .Contexts import *
from .Names import *
from .NameKinds import WildcardParamName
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
from .rewrites.Rewrites import patch, unpatch
from .reporting import *
from .reporting.messages import BadErased, ByNameParameterNotSupported, ErasedTypesCanOnlyBeFunctionTypes, ExpectedStartOfTopLevelDefinition, IdentifierExpected, IllegalContextBounds, IllegalLiteral, IllegalStartOfSimplePattern, IllegalStartOfStatement, IllegalStartSimpleExpr, MixedLeftAndRightAssociativeOps, RepeatedModifier, SyntaxMsg, UnboundPlaceholderParameter, UnboundWildcardType, VarArgsParamCannotBeGiven, VarArgsParamMustComeLast
from .config import Feature
from .config.Feature import sourceVersion
from .config.SourceVersion import *
from .config import SourceVersion
from .Chars import isWhitespace, isScalaLetter
from .Comments import Comment

object Parsers:
    from .ast.untpd import *
    case class OpInfo(operand: Tree, operator: Ident, offset: Offset)

    enum ParamOwner:
        case Class  # class or trait or enum
        case CaseClass  # case class or enum case
        case Def  # method
        case Type  # type alias or abstract type
        case ExtensionClause  # extension clause
        case PolyFun  # polymorphic function type or expression
        def isClass = #[ owner is a class ]# self == Class or self == CaseClass
        def acceptsVariance = self == Class or self == CaseClass or self == Type
        def acceptsCtxBounds(using Context) = self != PolyFun
    end ParamOwner

    def unimplementedExpr(using Context): Select = Select(scalaDot(nme.Predef), nme.???)

    def precedence(operator: Name): Int =
        """Compute the precedence of infix operator `operator`"""
        if (operator `eq` nme.ERROR): -1
        else:
            firstCh = operator.firstCodePoint
            if isScalaLetter(firstCh): 1
            else:
                match firstCh:
                case c'=' | c'!': 2  # corresponds to comparisons, set low so that === behaves like ==
                case c'|': 3
                case c'^': 4
                case c'&': 5
                case c'<' | c'>': 6
                case c':': 7
                case c'+' | c'-': 8
                case c'*' | c'/' | c'%': 9
                case _: 10

    def minPrec: Int = 1
    def maxPrec: Int = 10

    open class Parser(source: SourceFile, startFrom: Offset = 0, limit: Offset = -1)(using Context):
        """ Parse given interval in the sourcefile, or the whole source file if the
            interval is not defined.
        """
        open val `in`: Scanner = new Scanner(source, startFrom, limit)

        # in.debugTokenStream = true    // uncomment to see the token stream of the standard scanner, but not syntax highlighting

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
            if `in`.lastOffset > start: atSpan(start, point, `in`.lastOffset)(t) else: t

        open def atSpan[T <: Positioned](start: Offset)(t: T): T = atSpan(start, start)(t)

        inline def atNameSpan[T <: Tree](start: Offset)(inline tree: => T): T =
            backquoted = `in`.token == BACKQUOTED_IDENT
            atSpan(start, if backquoted: `in`.offset + 1 else: `in`.offset):
                tree.tap(t => if backquoted and not t.hasAttachment(Backquoted): t.pushAttachment(Backquoted, ()))

        open def startOffset(t: Positioned): Int = if t.span.exists: t.span.start else: `in`.offset

        open def expectedOffset: Int =
            """ in.offset, except if the current token is a synthetic token on a new line,
                in which case `lastOffset` is preferred.
            """
            current = `in`.sourcePos()
            last = `in`.sourcePos(`in`.lastOffset)
            if current.line != last.line and syntheticTokens.contains(`in`.token): `in`.lastOffset
            else: `in`.offset

        #[ -------------- TOKEN CLASSES ------------------------------------------- ]#

        open def isIdent = `in`.isIdent
        open def isIdent(name: Name) = `in`.isIdent(name)

        open def isNegatedNumber =
            isIdent(nme.raw.MINUS) and numericLitTokens.contains(`in`.lookahead.token)

        open def isSimpleLiteral = simpleLiteralTokens.contains(`in`.token) or isNegatedNumber
        open def isLiteral = isSimpleLiteral or `in`.token == INTERPOLATIONID

        open def isModifier: Boolean = modifierTokens.contains(`in`.token) or `in`.isSoftModifier
        """ Is current token a hard or soft modifier (in modifier position or not)?"""

        open def isExprIntro: Boolean =
            canStartExprTokens.contains(`in`.token) and not `in`.isSoftModifierInModifierPosition

        open def isDefIntro: Boolean =
            `in`.token == AT or defIntroTokens.contains(`in`.token) or `in`.isSoftModifierInModifierPosition

        #[ ------------- ERROR HANDLING ------------------------------------------- ]#

        #[protected]# var lastErrorOffset: Int := -1
        """ The offset where the last syntax error was reported, or if a skip to a
            safepoint occurred afterwards, the offset of the safe point.
        """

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

        open def syntaxError(msg: Message, offset: Int = `in`.offset): Unit =
            """ Issue an error at given offset if beyond last error offset
                and update lastErrorOffset.
            """
            if offset > lastErrorOffset:
                # `in.name` is only current for identifiers and keywords
                hasName = `in`.isIdent or isKeyword(`in`.token)
                length = if offset == `in`.offset and hasName: `in`.name.nn.show.length else: 0
                syntaxError(msg, Span(offset, offset + length))
                lastErrorOffset := `in`.offset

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

        open def syntaxError(msg: Message, span: Span): Unit =
            """ Unconditionally issue an error at given span, without
                updating lastErrorOffset.
            """
            report.error(msg, source.atSpan(span))

        open def syntaxErrorOrIncomplete(msg: Message, span: Span): Unit =
            if `in`.token == EOF: incompleteInputError(msg)
            else:
                syntaxError(msg, span)
                skip()

        inline def tryAccept(inline token: Int): Boolean =
            """ If the current token is `token`, advance and return true, otherwise return false."""
            if `in`.token == token:
                `in`.nextToken()
                True
            else: False

        open def accept(token: Int): Int =
            """ Consume one token of the specified type, or
               signal an error if it is not there.

               @return The offset at the start of the token to accept
            """
            offset = `in`.offset
            if `in`.token != token: syntaxErrorOrIncomplete(ExpectedTokenButFound(token, `in`.token))
            if `in`.token == token: `in`.nextToken()
            offset

        open def accept(name: Name): Int =
            """ Consume an identifier with the specified name, or
               signal an error if it is not there.

               @return The offset at the start of the token to accept
            """
            offset = `in`.offset
            if not isIdent(name): syntaxErrorOrIncomplete(em"`{name}` expected")
            if isIdent(name): `in`.nextToken()
            offset

        open def checkOneOf(tokens: *Int): Boolean =
            """ Signal an error if next token is not in the specified set"""
            if tokens.contains(`in`.token): True
            else:
                syntaxError(
                    em"{tokens.map(showToken).mkString(" or ")} expected but {showToken(`in`.token)} found",
                    expectedOffset
                )
                False

        open def errorTermTree(start: Offset): Tree =
            limit = if `in`.token == DEDENT: start else: `in`.offset
            atSpan(Span(start, limit))(unimplementedExpr)

        open def errorTypeTree(start: Offset): Tree =
            limit = if `in`.token == DEDENT: start else: `in`.offset
            atSpan(Span(start, limit))(scalaAny)

        open class ExpectedTokenButFound(expected: Token, found: Token, prefix: String = "")(using Context) extends SyntaxMsg(ErrorMessageID.ExpectedTokenButFoundID):
            """ Copied from messages to show Magic token strings instead of Scala's"""
            private def foundText = showToken(found)

            open def msg(using Context) =
                expectedText = if (Tokens.isIdentifier(expected)): "an identifier" else: showToken(expected)
                i"{prefix}{expectedText} expected, but {foundText} found"

            open def explain(using Context) =
                if (Tokens.isIdentifier(expected) and Tokens.isKeyword(found)):
                    s"\n            |If you want to use {foundText} as identifier, you may put it in backticks: `{Tokens.tokenString(found)}`.".stripMargin
                else: ""

        #[ ---- WRAPS ---- ]#

        # We just need the Type and Pattern bits
        private var currentMode := Mode.`None`

        private def withMode[T](mode: Mode)(body: => T): T =
            saved = currentMode
            currentMode := mode
            try: body
            finally: currentMode := saved

        #[ ---------- TREE CONSTRUCTION ------------------------------------------- ]#

        open def convertToParams(tree: Tree): ParamClause =
            """ Convert tree to formal parameter list"""
            mods = if `in`.token == CTXARROW: Modifiers(Given) else: EmptyModifiers
            match tree:
            case Parens(t): convertToParam(t, mods) :: Nil
            case Tuple(ts): ts.map(convertToParam(_, mods))
            case CollectionLiteral(ts, True): ts.map(convertToTypeParam)
            case t: convertToParam(t, mods) :: Nil

        open def convertToParam(tree: Tree, mods: Modifiers): ValDef =
            """ Convert tree to formal value parameter"""
            def fail() =
                syntaxError(em"not a legal formal parameter for a function literal", tree.span)
                makeParameter(nme.ERROR, tree, mods)

            match tree:
            case (param: ValDef): param.withMods(param.mods | mods.flags)
            case Ident(name) as id:
                makeParameter(name.asTermName, TypeTree(), mods).copyBackquotedFrom(id).withSpan(tree.span)
            # the following cases arise from ascriptions `x: T` parsed by exprInParens
            case Typed(_, tpt: TypeBoundsTree): fail()
            case Typed(Ident(name) as id, tpt):
                makeParameter(name.asTermName, tpt, mods).copyBackquotedFrom(id).withSpan(tree.span)
            case _: fail()

        open def convertToTypeParam(tree: Tree): TypeDef =
            """ Convert tree to type parameter"""
            def makeTypeParameter(name: TypeName) =
                cpy.TypeDef(tree)(name, TypeBoundsTree(EmptyTree, EmptyTree)).withFlags(Param)

            match tree:
            case (td: TypeDef): td
            case (id: Ident): makeTypeParameter(id.name.toTypeName)
            case _:
                syntaxError(em"not a legal type parameter for a polymorphic function literal", tree.span)
                makeTypeParameter(tpnme.ERROR)

        open def typesToParams(tps: List[Tree], paramOwner: ParamOwner, numLeadParams: Int, impliedMods: Modifiers): List[ValDef] =
            """ Convert context type list to synthetic type parameters"""
            var counter := numLeadParams

            def nextIdx =
                counter += 1
                counter

            paramFlags = if paramOwner.isClass: LocalParamAccessor else: Param
            tps.map(makeSyntheticParameter(nextIdx, _, paramFlags | Synthetic | impliedMods.flags))

        open def convertToElem(t: Tree): Tree =
            """ Convert tree to tuple element"""
            match t:
            case ByNameTypeTree(t1):
                syntaxError(ByNameParameterNotSupported(t), t.span)
                t1
            case ValDef(name, tpt, _) as t:
                if t.mods.`is`(Erased): report.error(ErasedTypesCanOnlyBeFunctionTypes(), t.srcPos)
                NamedArg(name, convertToElem(tpt)).withSpan(t.span)
            case _: t

        open def convertToTypeId(tree: Tree): Tree =
            """ Convert (qual)ident to type identifier"""
            match tree:
            case Ident(name) as id: cpy.Ident(id)(name.toTypeName)
            case Select(qual, name) as id: cpy.Select(id)(qual, name.toTypeName)
            case _:
                syntaxError(IdentifierExpected(tree.show), tree.span)
                tree

        open def identFromKW(): Ident =
            name = `in`.name.nn
            atSpan(`in`.skipToken())(Ident(name))

        open def emptyTypeTree(): TypeTree = TypeTree().withSpan(Span(`in`.lastOffset))

        open def mkBlock(stats: List[Tree]): Tree =
            """ Wrap statements in Block node"""
            def isExpr(stat: Tree) =
                match stat:
                case (_: (DefTree | ImportOrExport | ExtMethods | Break | Continue)): False
                case _: True

            if stats.nonEmpty and isExpr(stats.last):
                inits = stats.init
                last = stats.last
                if inits.isEmpty: last else: Block(inits, last)
            else: Block(stats, EmptyTree)

        extension (tree: Tree):
            open def copyBackquotedFrom(source: Tree): {tree} =
                if source.hasAttachment(Backquoted): tree.pushAttachment(Backquoted, ())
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
                case vd :: _: syntaxError(UnboundPlaceholderParameter(), vd.span)
                case _: ()
                placeholderParams := savedPlaceholderParams
                `in`.languageImportContext := savedLanguageImportContext

        open def isLastPlaceholder(t: Tree): Boolean =
            match t:
            case Ident(name1): placeholderParams.nonEmpty and name1 == placeholderParams.head.name
            case Typed(t1, _): isLastPlaceholder(t1)
            case Annotated(t1, _): isLastPlaceholder(t1)
            case Parens(t1): isLastPlaceholder(t1)
            case _: False

        open def isWildcardType(t: Tree): Boolean =
            match t:
            case (t: TypeBoundsTree): True
            case Parens(t1): isWildcardType(t1)
            case _: False

        open def rejectWildcardType(t: Tree): Tree =
            if isWildcardType(t):
                syntaxError(UnboundWildcardType(), t.span)
                scalaAny
            else: t

        #[ -------- COMBINATORS -------------------------------------------------------- ]#

        open def enclosed[T](tok: Token, body: => T): T =
            accept(tok)
            try: body
            finally: accept(tok + 1)

        open def enclosedWithCommas[T](tok: Token)(body: => T): T =
            """ Same as enclosed, but if closing token is missing, add `,` to the expected tokens
                in the error message, provided the next token could have followed a `,`.
            """
            accept(tok)
            closing = tok + 1
            isEmpty = `in`.token == closing
            ts = body
            if `in`.token != closing:
                followComma = if tok == LPAREN: canStartExprTokens else: canStartTypeTokens
                prefix = if not isEmpty and followComma.contains(`in`.token): "',' or " else: ""
                syntaxErrorOrIncomplete(ExpectedTokenButFound(closing, `in`.token, prefix))
            if `in`.token == closing: `in`.nextToken()
            ts

        open def inBraces[T](body: => T): T = enclosed(LBRACE, body)
        open def inBrackets[T](body: => T): T = enclosed(LBRACKET, body)
        open def indented[T](body: => T): T = enclosed(INDENT, body)
        open def maybeIndented[T](body: => T): T = if `in`.token == INDENT: indented(body) else: body
        open def inParensWithCommas[T](body: => T): T = enclosedWithCommas(LPAREN)(body)
        open def inBracketsWithCommas[T](body: => T): T = enclosedWithCommas(LBRACKET)(body)
        open def inBracesWithCommas[T](body: => T): T = enclosedWithCommas(LBRACE)(body)

        open def commaSeparated[T](part: () => T): List[T] =
            """ <part> {`,` <part>}"""
            `in`.currentRegion.withCommasExpected(commaSeparatedRest(part(), part))

        open def commaSeparatedRest[T](leading: T, part: () => T): List[T] =
            """ {`,` <part>}

                currentRegion.commasExpected has to be set separately.
            """
            if `in`.token == COMMA:
                ts = new ListBuffer[T] += leading
                while tryAccept(COMMA): ts += part()
                ts.toList
            else: leading :: Nil

        open def maybeNamed(op: () => Tree, isType: Boolean = False): () => Tree =
            () => if `in`.isIdent and `in`.lookahead.token == EQUALS: named(op, isType)() else: op()

        open def named(op: () => Tree, isType: Boolean = False): () => Tree =
            () =>
                atNameSpan(`in`.offset):
                    var name: Name := ident()
                    if isType: name := name.toTypeName
                    accept(EQUALS)
                    NamedArg(name, op())

        open def inRegion[T](f: Region => Region)(op: => T): T =
            cur = `in`.currentRegion
            `in`.currentRegion := f(cur)
            try: op
            finally: `in`.currentRegion := cur

        open def checkNextNotIndented(): Unit =
            """ Check that this is not the start of a statement that's indented relative to the current region."""
            nextIndentWidth = `in`.indentWidth(`in`.next.offset)
            if `in`.currentRegion.indentWidth < nextIndentWidth and `in`.currentRegion.closedBy == DEDENT:
                warning(em"Line is indented too far to the right, or a ':' is missing", `in`.next.offset)

        #[ --------- LOOKAHEAD --------------------------------------- ]#

        open def followingIsPrefixSpread(): Boolean =
            """ Is current ident a `*`, and is it potentially followed by an infix expression
                or type on the same line?
            """
            `in`.token == IDENTIFIER and `in`.name.nn == nme.raw.STAR and canStartInfixExprOrTypeTokens.contains(`in`.lookahead.token)
            and `in`.lookahead.lineOffset < 0

        open def followingIsTypeParam(): Boolean =
            """ Is the current token sequence necessarily a type parameter of a polyfunction
                and not an expression in a list?
                This recognizes patterns that start with
                  '@' | ident ('<:' | '>:' | '^' FOLLOW)
                where FOLLOW is one of '<:' | '>:' | ',' | ']'.
                Note: we need not consider ident followed by ':' since polyfunction type
                parameters can't have context bounds. This is important since otherwise we'd
                have an ambiguity with type ascriptions in list expressions. We also don't consider
                EOF in the follow set since an incomplete line "[A, B" is assumed to be a list expression.
            """
            `in`.token == AT or `in`.isIdent and:
                if `in`.lookahead.isIdent(nme.UPARROW):
                    lookahead = `in`.LookaheadScanner()
                    lookahead.nextToken()  # skip ident
                    lookahead.nextToken()  # skip ^
                    lookahead.token == SUBTYPE or lookahead.token == SUPERTYPE or lookahead.token == COMMA
                    or lookahead.token == RBRACKET
                else: `in`.lookahead.token == SUBTYPE or `in`.lookahead.token == SUPERTYPE

        open def followingIsTermParam(): Boolean =
            """ Is the current token sequence necessarily a term parameter of a lambda
                and not an expression in a tuple?
                This recognizes patterns that start with
                   'erased' ident  |  ident ':' ('->' | '=>')
            """
            `in`.isIdent(nme.erased) and (`in`.lookahead.isIdent or `in`.lookahead.token == USCORE) or `in`.isIdent and `in`.lookahead.token == COLON and:
                lookahead = `in`.LookaheadScanner()
                lookahead.nextToken()  # skip ident
                lookahead.nextToken()  # skip :
                lookahead.isRegularArrow

        open def followingIsColonArg() =
            """ If the  the next token a `:` that can start an argument? This is the case if
                no `:` is expected further out and the `:` cannot be confused with
                a type ascription (i.e. either not in (...) or at end of line)
            """
            `in`.token == COLON and not `in`.currentRegion.colonExpected
            and (not `in`.currentRegion.isClosedBy(RPAREN) or `in`.lookahead.isAfterLineEnd)

        #[ --------- OPERAND/OPERATOR STACK --------------------------------------- ]#

        var opStack: List[OpInfo] := Nil

        open def checkAssoc(offset: Token, op1: Name, op2: Name, op2LeftAssoc: Boolean): Unit =
            if (op1.isRightAssocOperatorName == op2LeftAssoc):
                syntaxError(MixedLeftAndRightAssociativeOps(op1, op2, op2LeftAssoc), offset)

        open def reduceStack(base: List[OpInfo], top: Tree, prec: Int, leftAssoc: Boolean, op2: Name | Null): Tree =
            """ Reduce operators on the stack with precedence higher than `prec`, or equal to `prec`
                if `leftAssoc` is true. `op2` is the operator that follows, or `null` at the end of
                the infix expression, where all remaining operators are reduced and there is no
                associativity to check.
            """
            if op2 != None and opStack != base and precedence(opStack.head.operator.name) == prec:
                checkAssoc(opStack.head.offset, opStack.head.operator.name, op2, leftAssoc)

            def recur(top: Tree): Tree =
                if opStack == base: top
                else:
                    opInfo = opStack.head
                    opPrec = precedence(opInfo.operator.name)
                    if prec < opPrec or leftAssoc and prec == opPrec:
                        opStack := opStack.tail
                        recur:
                            atSpan(opInfo.operator.span `union` opInfo.operand.span `union` top.span):
                                InfixOp(opInfo.operand, opInfo.operator, top)
                    else: top

            recur(top)

        open def infixOps(first: Tree, operand: () => Tree, isOperator: => Boolean, isType: Boolean = False): Tree =
            """   operand { op operand }

                respecting rules of associativity and precedence.
            """
            base = opStack

            def recur(top: Tree): Tree =
                if isOperator and (not `in`.name.nn.isOpAssignmentName or `in`.token == BACKQUOTED_IDENT):
                    op = if isType: typeIdent() else: termIdent()
                    top1 = reduceStack(base, top, precedence(op.name), not op.name.isRightAssocOperatorName, op.name)
                    opStack := OpInfo(top1, op, `in`.offset) :: opStack
                    recur(operand())
                else: reduceStack(base, top, minPrec, leftAssoc = True, None)

            recur(first)
        end infixOps

        #[ -------- IDENTIFIERS AND LITERALS ------------------------------------------- ]#

        open def ident(): TermName =
            """ Accept identifier and return its name as a term name."""
            if isIdent:
                name = `in`.name.nn
                `in`.nextToken()
                name
            else:
                syntaxErrorOrIncomplete(ExpectedTokenButFound(IDENTIFIER, `in`.token))
                nme.ERROR

        open def termIdent(): Ident =
            """ Accept identifier and return Ident with its name as a term name."""
            makeIdent(`in`.token, `in`.offset, ident())

        open def typeIdent(): Ident =
            """ Accept identifier and return Ident with its name as a type name."""
            makeIdent(`in`.token, `in`.offset, ident().toTypeName)

        private def makeIdent(tok: Token, offset: Offset, name: Name) =
            tree = Ident(name)
            if tok == BACKQUOTED_IDENT: tree.pushAttachment(Backquoted, ())
            # Make sure that even trees with parsing errors have an offset that is within the offset
            errorOffset = offset `min` (`in`.lastOffset - 1)
            if (tree.name == nme.ERROR and tree.span == NoSpan): tree.withSpan(Span(errorOffset, errorOffset))
            else: atSpan(offset)(tree)

        open def wildcardIdent(isType: Boolean = False): Ident =
            atSpan(`in`.skipToken())(Ident(if isType: tpnme.WILDCARD else: nme.WILDCARD))

        open def selector(t: Tree): Tree =
            backquoted = `in`.token == BACKQUOTED_IDENT
            sel = atSpan(startOffset(t), `in`.offset)(Select(t, ident()))
            if backquoted: sel.pushAttachment(Backquoted, ())
            sel

        open def dotSelectors(t: Tree): Tree =
            """ DotSelectors ::= { `.' id }"""
            if tryAccept(DOT): dotSelectors(selector(t)) else: t

        open def classQualifierOpt(): Ident =
            """ ClassQualifier ::= `[' id `]'"""
            if `in`.token == LBRACKET: inBrackets(atSpan(`in`.offset)(typeIdent())) else: EmptyTypeIdent

        open def simpleRef(): Tree =
            """ SimpleRef  ::= [('self' | 'super') [ClassQualifier] '.'] id"""
            tok = `in`.token
            if tok == SELF or tok == SUPER:
                atSpan(`in`.skipToken()):
                    t =
                        if tok == SUPER: Super(This(EmptyTypeIdent), classQualifierOpt()) else: This(classQualifierOpt())

                    accept(DOT)
                    selector(t)
            else: termIdent()

        open def simpleRefOrSelf(): Tree =
            """ SimpleRefOrSelf  ::=  SimpleRef  |  Self
                Self             ::=  'self' [ClassQualifier]
            """
            if `in`.token == SELF: atSpan(`in`.skipToken())(This(classQualifierOpt())) else: simpleRef()

        open def pathRef(): Tree = dotSelectors(simpleRef())
        """ PathRef         ::=  SimpleRef {'.' id}"""

        open def singleton(): Tree = dotSelectors(simpleRefOrSelf())
        """ Singleton    ::=  (SimpleRef | Self) {'.' id}"""

        open def qualId(): Tree = dotSelectors(termIdent())
        """  QualId       ::=  id {'.' id}"""

        open def typeQualId(): RefTree = convertToTypeId(qualId()).asInstanceOf[RefTree]
        """ A QualId converted to a type identifier"""

        open def boundName(): TermName =
            """ BoundName        ::=  id | '_'"""
            if tryAccept(USCORE): WildcardParamName.fresh() else: ident()

        open def literal(inSingleton: Boolean = False): Tree =
            """ Literal     ::=  [‘-’] numericLiteral
                              |  stringLiteral
                              |  'True'  |  'False'  |  'None'

                The span of a negated literal includes the `-` sign.
            """
            start = `in`.offset
            isNegated = `in`.isIdent(nme.raw.MINUS)
            if isNegated: `in`.nextToken()
            def digits0 = `in`.removeNumberSeparators(`in`.strVal.nn)
            def digits = if isNegated: "-" + digits0 else: digits0

            def num(kind: NumberKind): Tree =
                d = digits
                if d.isEmpty:
                    syntaxError(IllegalLiteral(), start)
                    atSpan(start, `in`.skipToken())(Literal(Constant.fromValue(None)))
                else: atSpan(start, `in`.skipToken())(Number(d, kind))

            if not inSingleton:
                # Return generic Number representation for numeric literals unless we are
                # in a singleton context where no expected type is available.
                match `in`.token:
                case INTLIT: return num(NumberKind.Whole(`in`.base))
                case DECILIT: return num(NumberKind.Decimal)
                case EXPOLIT: return num(NumberKind.Floating)
                case _: ()
            from scala.util.FromDigits import *

            def lit[T](value: T)(using Constant.ValueToConstant[T]): Tree =
                atSpan(start, `in`.skipToken())(Literal(Constant.fromValue(value)))

            try:
                match `in`.token:
                case INTLIT: lit(intFromDigits(digits, `in`.base))
                case DECILIT | EXPOLIT: lit(doubleFromDigits(digits))
                case STRINGLIT:
                    str = `in`.strVal.nn
                    strOffset = start + `in`.delimCount
                    if `in`.multiline and trim.needsTrim(str, strOffset): lit(trim(str, strOffset)) else: lit(str)
                case TRUE: lit(True)
                case FALSE: lit(False)
                case NONE: lit(None)
            except FromDigitsException as ex:
                syntaxErrorOrIncomplete(ex.getMessage.toMessage)
                lit(None)
        end literal

        open def interpolatedString(inPattern: Boolean): Tree =
            start = `in`.offset
            segmentBuf = new ArrayBuffer[Tree]
            interpolator = `in`.name.nn
            startOffset = `in`.charOffset
            `in`.nextToken()
            def interpolationExpr() = atSpan(`in`.offset)(inBraces(if inPattern: pattern() else: block()))
            var offsetCorrection := `in`.delimCount
            var needsTrim: Boolean := False

            def strLit() =
                start = `in`.offset + offsetCorrection
                value = `in`.strVal.nn
                if offsetCorrection != 0: #[ we see the first segment ]# needsTrim := `in`.multiline and trim.needsTrim(value, start)
                `in`.nextToken()
                atSpan(start, start, start + value.length)(Literal(Constant(value)))

            while `in`.token == STRINGPART:
                segmentBuf += Thicket(strLit(), interpolationExpr())
                offsetCorrection := 0
            if `in`.token == STRINGLIT:
                dedentWidth = trim.lastIndent(`in`.strVal.nn)
                segmentBuf += strLit()
                if needsTrim:
                    for i in 0 `until` segmentBuf.length:
                        segmentBuf(i) :=
                            trim(segmentBuf(i), dedentWidth, isFirst = i == 0, isLast = i == segmentBuf.length - 1)
            atSpan(start)(InterpolatedString(interpolator, segmentBuf.toList))
        end interpolatedString

        object trim:
            """ Trimming multiline strings"""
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
                " Trim the start of a '''-literal, that ends up to and including the\n first \\n, provided all characters are whitespace."
                var i := 0
                while i < cs.length and isWhitespace(cs(i)): i += 1
                if i < cs.length and cs(i) == Chars.LF: Cut(0, i + 1) :: Nil else: Nil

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

            def needsTrim(str: String, strOffset: Int): Boolean =
                """ A multi-line string needs trimming it it has only whitespace between the starting
                    quote and the next line.
                """
                trimStart(str, strOffset).nonEmpty

            def apply(str: String, strOffset: Int): String =
                """ Trim a non-interpolated multiline string `str` if necessary.
                    The string without leading quotes starts at `strOffset`.
                """
                trimAll(str, lastIndent(str), strOffset, isFirst = True, isLast = True)

            def apply(tree: Tree, width: IndentWidth, isFirst: Boolean, isLast: Boolean): Tree =
                """ Trim part of an interpolated multiline string literal"""
                match tree:
                case Thicket(lit :: rest): Thicket(apply(lit, width, isFirst, isLast) :: rest)
                case Literal(Constant(str: String)):
                    trimmed = trimAll(str, width, startOffset(tree), isFirst, isLast)
                    cpy.Literal(tree)(Constant(trimmed))
        end trim

        #[ ------------- NEW LINES ------------------------------------------------- ]#

        open def newLineOptWhenFollowedBy(token: Int): Unit =
            # note: next is defined here because current == NEWLINE
            if `in`.token == NEWLINE and `in`.next.token == token: `in`.nextToken()

        #[ ------------- TYPES ------------------------------------------------------ ]#

        open def typ(): Tree =
            """ Type   ::=  Type1  |  INDENT Type1 DEDENT"""
            if `in`.token == INDENT: indented(type1()) else: type1()

        open def type1(): Tree =
            """ Type1           ::=  FunType
                                  |  MatchType
                                  |  InfixType
                FunType         ::=  ParamsOfFunType (Arrow | ContextArrow) Type
                                  |  TypeParams '->' Type
                MatchType       ::=  'match' InfixType ':' TypeCaseClause { TypeCaseClause }
            """
            start = `in`.offset

            def functionRest(params: List[Tree]): Tree =
                atSpan(start, `in`.offset):
                    paramSpan = Span(start, `in`.lastOffset)

                    var funMods :=
                        match `in`.token:
                        case ARROW: Modifiers(Impure)
                        case CTXARROW: Modifiers(Impure | Given)
                        case THINCTXARROW: Modifiers(Given)
                        case THINARROW: EmptyModifiers

                    `in`.nextToken()
                    resType = if funMods.`is`(Impure): typ() else: capturesAndResult(typ)
                    if funMods.flags.isEmpty: Function(params, resType)
                    else:
                        if funMods.`is`(Given) and params.isEmpty:
                            funMods &~= Given
                            syntaxError(em"context function types require at least one parameter", paramSpan)
                        FunctionWithMods(params, resType, funMods)

            if `in`.token == LBRACKET:
                start = `in`.offset
                tparams = typeParamsOpt(ParamOwner.PolyFun)
                arrowOffset = accept(THINARROW)
                body = typ()
                atSpan(start, arrowOffset)(PolyFunction(tparams, body))
            else if `in`.token == MATCH:
                atSpan(`in`.skipToken()):
                    selector = `in`.currentRegion.withColonExpected(infixType())
                    accept(COLON)
                    MatchTypeTree(EmptyTree, selector, caseClauses(typeCaseClause))
            else:
                t = infixType()
                if `in`.isArrow:
                    match t:
                    case Thicket(params): functionRest(params)
                    case t: functionRest(t :: Nil)
                else: rejectWildcardType(t)
        end type1

        open def typeCaseClause(): CaseDef =
            """ TypeCaseClause  ::=  ‘case’ (InfixType | ‘_’) ':' Type"""
            atSpan(accept(CASE)):
                pat =
                    `in`.currentRegion.withColonExpected:
                        if `in`.token == USCORE and `in`.lookahead.token == COLON: wildcardIdent(isType = True)
                        else: withMode(currentMode | Mode.Pattern)(infixType())

                accept(COLON)
                CaseDef(pat, EmptyTree, typ())

        open def infixType(): Tree =
            """ InfixType  ::=  CapType
                                InfixTypeArg op InfixTypeArg {op InfixTypeArg}
                InfixTypeArg ::= CapType |  ‘?’  |  '_'
            """
            t =
                if (`in`.token == USCORE or `in`.isIdent(nme.?)) and `in`.lookahead.isOperator: wildcardType()
                else: capType()

            infixOps(t, infixTypeArg, `in`.isOperator, isType = True)

        open def infixTypeArg(): Tree =
            if `in`.token == USCORE or `in`.isIdent(nme.?): wildcardType() else: capType()

        open val capType: () => Tree =
            """ CapType   ::=  AnnotType ['^' [CapSet]]"""
            () =>
                start = `in`.offset
                t = annotType()
                if `in`.isIdent(nme.UPARROW):
                    atSpan(start):
                        `in`.nextToken()
                        Retains(t, if `in`.token == LBRACE: capSet() else: EmptyTree)
                else: t

        open def annotType(): Tree =
            """ AnnotType ::= SimpleType {Annotation}"""
            start = `in`.offset
            var t := simpleType()
            while `in`.token == AT: t := atSpan(start)(Annotated(t, annot()))
            t

        open def simpleType(): Tree =
            """ SimpleType        ::=  PathRef [TypeArgs]
                                    |  ‘(’ [{TypeOrBounds}_','] ‘)’
                                    |  ‘(’ {NameAndType}_',' ‘)’
                                    |  '(' '_' ':' Type ')'.id [TypeArgs]
                                    |  RefinedType
                                    |  SetType
                                    |  SimpleType '?'
                NameAndType       ::=  id ':' TypeOrBounds
            """
            start = `in`.offset

            var t :=
                match `in`.token:
                case IDENTIFIER | BACKQUOTED_IDENT | SUPER | SELF:
                    if `in`.isIdent(nme.?): syntaxError(em"No wildcard type allowed here")
                    withMode(currentMode | Mode.Type)(typeArgsOpt(convertToTypeId(pathRef())))
                case LPAREN:
                    atSpan(`in`.skipToken()):
                        match elemsOrParamsOfFunType():
                        case TypeBoundsTree(EmptyTree, EmptyTree, EmptyTree) :: Nil if `in`.token == COLON:
                            `in`.nextToken()
                            qual = typ()
                            accept(RPAREN)
                            accept(DOT)
                            withMode(currentMode | Mode.Type)(typeArgsOpt(convertToTypeId(selector(qual))))
                        case args:
                            accept(RPAREN)
                            if `in`.isArrow: Thicket(args) else: makeTupleOrParens(args.mapConserve(convertToElem))  # will be picked up in enclosing typ()
                case LBRACE:
                    atSpan(`in`.offset):
                        inBraces:
                            if (`in`.isIdent or `in`.token == USCORE) and `in`.lookahead.token == COLON: refinedType()
                            else: setType()
                case _:
                    start = `in`.lastOffset
                    syntaxErrorOrIncomplete(em"Type expected but {tokenString(`in`.token)} found", expectedOffset)
                    errorTypeTree(start)

            def isPostfixBefore(next: TokenData) =
                not canStartTypeTokens.contains(next.token) or next.isOperator or next.isAfterLineEnd

            while `in`.isIdent(nme.?) and isPostfixBefore(`in`.lookahead):
                t := atSpan(start, `in`.offset)(PostfixOp(t, typeIdent()))
            t

        open def elemsOrParamsOfFunType(): List[Tree] =
            """ SimpleType        ::=  ...
                                    |  ‘(’ [{TypeOrBounds}_','] ‘)’
                                    |  ‘(’ {NameAndType}_',' ‘)’
                ParamsOfFunType   ::=  InfixType
                                    |  ‘(’ [ ContextTypes | {FunParam}_',' ] ‘)’

                Parens (...) are processed by caller.
            """
            if `in`.token == RPAREN: Nil
            else:
                paramStart = `in`.offset

                def paramMods(): Modifiers =
                    if `in`.isIdent(nme.erased): addModifier(EmptyModifiers) else: EmptyModifiers

                leadingMods = paramMods()
                `in`.currentRegion.withCommasExpected:
                    match paramTypeOrBounds():
                    case Ident(name) as id if name != tpnme.WILDCARD and `in`.token == COLON:
                        def funParam(start: Offset) =
                            atSpan(start):
                                mods = paramMods()
                                id = termIdent()
                                funParamRest(`in`.offset, id.name.toTermName, id, mods)

                        commaSeparatedRest(
                            funParamRest(paramStart, name.toTermName, id, leadingMods),
                            () => funParam(`in`.offset)
                        )
                    case t:
                        if leadingMods.`is`(Erased):
                            report.error(em"Erased function parameter must be named", leadingMods.mods.head.srcPos)
                        commaSeparatedRest(t, paramTypeOrBounds)

        open def funParamRest(start: Offset, name: TermName, nameId: Ident, mods: Modifiers = EmptyModifiers): ValDef =
            """ FunParam   ::= ['erased'] id ':' ParamType"""
            atSpan(start):
                accept(COLON)
                makeParameter(name, paramType(), mods).copyBackquotedFrom(nameId)

        open def refinedType(): Tree =
            """ RefinedType  ::=  '{' BoundName ':' Type 'with' Refinements '}'
                Refinements  ::=  {Dcl}_semi  |  ':' INDENT {Dcl}_semi DEDENT

                Braces `{...}` are parsed by caller.
            """
            id = if `in`.token == USCORE: wildcardIdent() else: termIdent()
            accept(COLON)
            tpt = typ()
            prefix = if id.name == nme.WILDCARD: tpt else: Typed(id, tpt)
            accept(WITH)

            refinements =
                if tryAccept(COLON): indented(statSeq(refineDcl, "refinement"))
                else: statSeq(refineDcl, "refinement")

            RefinedTypeTree(prefix, refinements)

        open def setType(): Tree =
            """ SetType  ::=  {' [{CapRef | Literal}_','] '}'

                Braces `{...}` are parsed by caller.
            """
            `in`.currentRegion.withCommasExpected:
                SetTypeTree:
                    if `in`.token == RBRACE: Nil
                    else: commaSeparated(() => if isSimpleLiteral: literal(inSingleton = True) else: capRef())

        open def refineDcl(stats: ListBuffer[Tree]): Unit =
            match defOrDcl(`in`.offset, EmptyModifiers):
            case (tree: DefDef) if tree.termParamss.nestedExists(not _.rhs.isEmpty):
                syntaxError(em"refinement cannot have default arguments")
            case (tree: ValOrDefDef):
                if tree.rhs.isEmpty: stats += tree else: syntaxError(em"refinement cannot have a right-hand side")
            case (tree: TypeDef):
                if not tree.isClassDef: stats += tree else: syntaxError(em"refinement cannot be a class or trait")
            case _: syntaxError(em"this kind of definition cannot be a refinement")

        open def typeArgsOpt(t: Tree): Tree =
            """ TypeArgs   ::=  ‘[’ TypeArg {‘,’ TypeArg} ‘]’"""
            if `in`.token == LBRACKET:
                atSpan(startOffset(t)):
                    inBracketsWithCommas:
                        args = commaSeparated(typeArg)
                        if currentMode.`is`(Mode.Type): AppliedTypeTree(t, args)
                        else: TypeApply(t, args.map(rejectWildcardType))
            else: t

        open def acceptWildcard(): Offset =
            if `in`.token == USCORE and not currentMode.`is`(Mode.Pattern) and `in`.lookahead.token != COLON:
                syntaxError(em"`_` can only be used in a type that occurs in a pattern")
            `in`.skipToken()

        open def wildcardType(): Tree =
            """ WildcardType  ::=  '_' | '?'"""
            atSpan(acceptWildcard())(TypeBoundsTree(EmptyTree, EmptyTree))

        open def typeOrBounds(): Tree =
            """ TypeArg        ::=  [id '='] TypeOrBounds
                TypeOrBounds   ::=  Type  |  (‘?’ | '_') TypeBounds
                (_ TypeBounds only in type patterns)
            """
            if (`in`.token == USCORE or `in`.isIdent(nme.?)) and not `in`.lookahead.isOperator:
                start = acceptWildcard()
                typeBounds().withSpan(Span(start, `in`.lastOffset, start))
            else: typ()

        open val typeArg: () => Tree = (maybeNamed(typeOrBounds, isType = True): @unchecked)  # silence initialization error

        open def typeBounds(): TypeBoundsTree =
            """ TypeBounds ::= [`>:' Type ] [`<:' Type ]"""
            def bound(tok: Int): Tree = if tryAccept(tok): typ() else: EmptyTree
            atSpan(`in`.offset)(TypeBoundsTree(bound(SUPERTYPE), bound(SUBTYPE)))

        open def nameAndType() =
            """ NameAndType       ::=  id ':' TypeOrBounds"""
            atSpan(`in`.offset):
                name = ident()
                accept(COLON)
                NamedArg(name, typeOrBounds())

        open def capSet(): Tree =
            """  CapSet ::=  '{' [CapRef {',' CapRef}] '}'"""
            atSpan(`in`.offset):
                SetTypeTree(inBraces(if `in`.token == RBRACE: Nil else: commaSeparated(capRef)))

        open def capRef(): Tree =
            """ CapRef        ::=  Singleton [OnlyFilter] {ExcludeFilter} ['.' 'rd']
                                |  'rd'
                OnlyFilter    ::=  `.` `only` `[` QualId `]`
                ExcludeFilter ::=  `.` `exclude` `[` QualId `]`
            """
            def restrictedOpt(ref: Tree): Tree =
                if `in`.token == DOT and `in`.lookahead.isIdent(nme.only):
                    atSpan(startOffset(ref)):
                        `in`.nextToken()
                        `in`.nextToken()
                        Only(ref, inBrackets(typeQualId()))
                else: ref

            def exceptOpt(ref: Tree): Tree =
                if `in`.token == DOT and `in`.lookahead.isIdent(nme.exclude):
                    ref1 =
                        atSpan(startOffset(ref)):
                            `in`.nextToken()
                            `in`.nextToken()
                            Exclude(ref, inBrackets(typeQualId()))

                    exceptOpt(ref1)
                else: ref

            def readOnlyOpt(ref: Tree): Tree =
                if `in`.token == DOT and `in`.lookahead.isIdent(nme.rd):
                    atSpan(startOffset(ref)):
                        `in`.nextToken()
                        `in`.nextToken()
                        ReadOnly(ref)
                else: ref

            # Like singleton(), but stops at a selection of `only`, `exclude` or `rd`
            def recur(ref: Tree): Tree =
                ref1 = readOnlyOpt(exceptOpt(restrictedOpt(ref)))
                if (ref1 `eq` ref) and `in`.token == DOT:
                    `in`.nextToken()
                    recur(selector(ref))
                else: ref1

            recur(simpleRefOrSelf())
        end capRef

        open def capturesAndResult(core: () => Tree): Tree =
            """ `{...} T` following a `->` arrow."""
            match core():
            case (cs: SetTypeTree) if canStartTypeTokens.contains(`in`.token):
                CapturesAndResult(cs.elems, core())
            case t: t

        #[ ----------- EXPRESSIONS ------------------------------------------------ ]#

        open def suiteExpr(): Tree = suiteOr(expr())
        """ SuiteExpr         ::=  Suite
                                |  Expr
        """

        inline def suiteOr(inline op: Tree): Tree = if `in`.token == COLON: suite() else: op

        open def suite(): Tree =
            """ Suite             ::=  `:` {Expr}_';'      # if all Exprs are on one line"""
            accept(COLON)
            start = `in`.offset
            t = expr()
            if `in`.token == SEMI:
                buf = new ListBuffer[Tree] += t
                while `in`.token == SEMI:
                    `in`.nextToken()
                    if source.offsetToLine(`in`.offset) == source.offsetToLine(start): buf += expr()
                mkBlock(buf.toList)
            else: t

        open def expr(): Tree =
            """ Expr        ::=  INDENT block DEDENT
                              |  ParamPrefix Expr
                              |  [‘inline’] ‘if’ Conditional
                              |  ['inline'] MatchExpr
                              |  ‘while’ SuiteExpr Suite
                              |  ‘try’ Suite
                                 ( Except {Except} ['finally' Suite]
                                 | 'finally' Suite )
                              |  'raise' [SuiteExpr ['from' SuiteExpr]]
                              |  'return' [SuiteIfOuter | Expr]
                              |  ForPrefix Suite
                              |  'with' TestExpr ['as' id] Suite
                              |  {Assignee}_',' ':=' Expr
                              |  TestExpr {assignop TestExpr}
                ParamPrefix ::=  FunParams (‘=>’ | ‘?=>’)
                              |  TypeParams ‘=>’
                FunParams   ::=  ‘(’ {Binding}_‘,’ ‘)’
                              |  BoundName
                Assignee    ::=  [SimpleExpr '.'] id
                              |  SimpleExpr Arguments

                This method handles translation of placeholders `_` to implicit function parameters.
                The parsing proper is done in expr1.
            """
            saved = placeholderParams
            placeholderParams := Nil

            # erased and by-name placeholders come from named definitions created in
            # exprsInParensOrBindings. They must be followed by a function arrow,
            # so any such placeholders showing up here are errors.
            def checkPlaceholder(param: ValDef): Boolean =
                if param.mods.`is`(Erased):
                    syntaxError(BadErased(), param.span)
                    False
                else if param.tpt.isInstanceOf[ByNameTypeTree]:
                    syntaxError(em"no by name parameter allowed here", param.span)
                    False
                else: True

            def wrapPlaceholders(t: Tree) =
                try:
                    if placeholderParams.isEmpty: t
                    else:
                        realPlaceholders = placeholderParams.filter(checkPlaceholder)
                        if realPlaceholders.isEmpty: t else: new WildcardFunction(realPlaceholders.reverse, t)
                finally: placeholderParams := saved

            t = expr1()
            if isLastPlaceholder(t):
                placeholderParams := placeholderParams ::: saved
                t
            else: wrapPlaceholders(t)
        end expr

        open def expr1(): Tree =
            match `in`.token:
            case INDENT: indented(block())
            case IF: conditional(`in`.offset, If)
            case WHILE:
                atSpan(`in`.skipToken()):
                    cond = `in`.currentRegion.withColonExpected(suiteExpr())
                    body = suite()
                    WhileDo(cond, body)
            case TRY:
                atSpan(`in`.skipToken()):
                    body = suite()
                    if `in`.token == EXCEPT or `in`.token == FINALLY:
                        casesBuf = new ListBuffer[Except]
                        while `in`.token == EXCEPT: casesBuf += `except`()
                        finalizer = if tryAccept(FINALLY): suite() else: EmptyTree
                        TryExcept(body, casesBuf.toList, finalizer)
                    else:
                        syntaxError(em"'except' or 'finally' expected but {showToken(`in`.token)} found")
                        body
            case RAISE:
                atSpan(`in`.skipToken()):
                    var exc: Tree := EmptyTree
                    if canStartExprTokens.contains(`in`.token) or `in`.token == COLON:
                        exc := suiteExpr()
                        if tryAccept(FROM): exc := Thicket(exc, suiteExpr())  # TODO: Maybe drop?
                    Throw(exc)
            case RETURN:
                atSpan(`in`.skipToken()):
                    result =
                        if followingIsColonArg(): suite()
                        else if isExprIntro: expr()
                        else: EmptyTree

                    Return(result, EmptyTree)
            case FOR:
                atSpan(`in`.offset):
                    gen = `in`.currentRegion.withColonExpected(forPrefix())
                    body = suite()
                    ForDo(gen :: Nil, body)
            case WITH:
                atSpan(`in`.skipToken()):
                    t = `in`.currentRegion.withColonExpected(testExpr())
                    binding = if tryAccept(AS): termIdent() else: EmptyTree
                    body = suite()
                    With(t, binding, body)
            case MATCH: matchExpr(`in`.offset, Match)
            case _:
                if isIdent(nme.inline) and BitSet(IF, MATCH).contains(`in`.lookahead.token):
                    start = `in`.skipToken()
                    if `in`.token == IF: conditional(start, InlineIf) else: matchExpr(start, InlineMatch)
                else:
                    t = testExpr()
                    if `in`.isFatArrow: funExpr(t)
                    else if `in`.token == ASSIGN: assignExpr(t)
                    else: opAssignments(t)
        end expr1

        open def funExpr(paramExpr: Tree): Tree =
            """ Expr  ::=  ... | ParamPrefix Expr"""
            placeholderParams := Nil  # don't interpret `_' to the left of `=>` as placeholder
            params = convertToParams(paramExpr)
            if `in`.token == CTXARROW and params.isEmpty:
                #[ TODO: Move to desugar ]# syntaxError(
                    em"context function literals require at least one formal parameter",
                    Span(startOffset(paramExpr), `in`.lastOffset)
                )

            isTypeParams =
                match params:
                case (_: TypeDef) :: _: True
                case _: False

            arrowOffset = `in`.skipToken()
            checkNoEscapingPlaceholders:
                atSpan(startOffset(paramExpr), arrowOffset):
                    body = expr()
                    if isTypeParams:
                        def checkFunction(tree: Tree): Unit =
                            match tree:
                            case Parens(tree1): checkFunction(tree1)
                            case Block(Nil, tree1): checkFunction(tree1)
                            case (t: Function): ()
                            case _:
                                syntaxError(
                                    em"Implementation restriction: polymorphic function literals must have a value parameter",
                                    arrowOffset
                                )

                        checkFunction(body)
                        PolyFunction(params, body)
                    else: Function(params, body)

        open def assignExpr(t: Tree): Tree =
            """ Expr  ::=  ... | {Assignee}_',' ':=' Expr"""
            match t:
            case Ident(_) | Select(_, _) | Apply(_, _) if not isLastPlaceholder(t):
                atSpan(startOffset(t), `in`.skipToken())(Assign(t, expr()))
            case _:
                syntaxError(em"illegal left-hand side of assignment", t.span)
                `in`.nextToken()
                expr()

        open def opAssignments(t: Tree): Tree =
            """ Expr  ::=  ... | TestExpr {assignop TestExpr}"""
            if `in`.token == IDENTIFIER and `in`.name.nn.isOpAssignmentName:
                opAssignments(atSpan(startOffset(t), `in`.offset)(InfixOp(t, termIdent(), testExpr())))
            else: t

        open def conditional(start: Offset, mkIf: (Tree, Tree, Tree) => If, canOmitThen: Boolean = False): If =
            """ Conditional ::= SuiteExpr Suite ['else' Suite | ('elif' | 'else' 'if') Conditional]
                Check       ::= SuiteExpr ['else' Suite]

               (start token is the token before)
            """
            atSpan(start, `in`.offset):
                `in`.nextToken()
                cond = `in`.currentRegion.withColonExpected(suiteExpr())
                thenp = if `in`.token == COLON or not canOmitThen: suite() else: EmptyTree

                elsep =
                    if tryAccept(ELSE): if `in`.token == IF: expr() else: suite()
                    else if `in`.token == ELIF and not thenp.isEmpty: conditional(`in`.offset, mkIf)
                    else: EmptyTree

                mkIf(cond, thenp, elsep)

        open def `except`(): Except =
            """ Except            ::=  'except' [InfixType ['as' id]] Suite"""
            atSpan(accept(EXCEPT)):
                if `in`.token == COLON: Except(EmptyTree, atSpan(`in`.offset)(Ident(nme.WILDCARD)), suite())
                else:
                    tpt = `in`.currentRegion.withColonExpected(infixType())
                    id = asNameOpt()
                    rhs = suite()
                    Except(tpt, id, rhs)

        open def asNameOpt(): Ident =
            """ AsNameOpt ::= ['as' id]"""
            if tryAccept(AS): termIdent() else: atSpan(`in`.offset)(Ident(nme.WILDCARD))

        open def matchExpr(start: Offset, mkMatch: (Tree, List[CaseDef]) => Match): Match =
            """  MatchExpr ::=  'match' SuiteExpr ':' CaseClauses"""
            atSpan(start, `in`.skipToken()):
                selector = `in`.currentRegion.withColonExpected(suiteExpr())
                accept(COLON)
                mkMatch(selector, caseClauses(caseClause))

        open def caseClauses(clause: () => CaseDef): List[CaseDef] =
            """ CaseClauses         ::= CaseClause {[nl] CaseClause}
                TypeCaseClauses     ::= TypeCaseClause {[nl] TypeCaseClause}
            """
            maybeIndented:
                buf = new ListBuffer[CaseDef]
                buf += clause()
                while:
                    newLineOptWhenFollowedBy(CASE)
                    `in`.token == CASE
                : buf += clause()
                buf.toList

        open def caseClause(): CaseDef =
            """ CaseClause     ::=  ‘case’ Pattern [Guard] (Suite | 'if' MatchExpr)
                Guard          ::=  [nl] 'if' (OrExpr | Suite)
            """
            atSpan(accept(CASE)):
                pat = `in`.currentRegion.withColonExpected(withMode(currentMode | Mode.Pattern)(pattern()))
                newLineOptWhenFollowedBy(IF)

                guard =
                    if `in`.token == IF and `in`.lookahead.token != MATCH:
                        `in`.nextToken()
                        `in`.currentRegion.withColonExpected(suiteOr(orExpr()))
                    else: EmptyTree

                rhs = if tryAccept(IF): matchExpr(`in`.offset, SubMatch) else: suite()
                CaseDef(pat, guard, rhs)

        open def testExpr(): Tree =
            """ TestExpr    ::=  OrExpr ['if' OrExpr 'else' TestExpr]"""
            t = orExpr()
            if `in`.token == IF:
                atSpan(startOffset(t)):
                    `in`.nextToken()
                    cond = orExpr()
                    accept(ELSE)
                    elsep = testExpr()
                    PostfixIf(t, cond, elsep)
            else: t

        open def orExpr(): Tree =
            """ OrExpr  ::=  AndExpr {'or' (AndExpr | Suite)}"""
            orExprRest(andExpr())

        open def orExprRest(t: Tree): Tree =
            if `in`.token == OR:
                atSpan(startOffset(t)):
                    op = identFromKW()
                    t2 = suiteOr(andExpr())
                    InfixOp(t, op, orExprRest(t2))
            else: t

        open def andExpr(): Tree =
            """ AndExpr  ::=  NotExpr {'and' (NotExpr | Suite)}"""
            andExprRest(notExpr())

        open def andExprRest(t: Tree): Tree =
            if `in`.token == AND:
                atSpan(startOffset(t)):
                    op = identFromKW()
                    t2 = suiteOr(notExpr())
                    InfixOp(t, op, andExprRest(t2))
            else: t

        open def notExpr(): Tree =
            """ NotExpr    ::=  Comparison  |  'not' (Comparison | Suite)"""
            if `in`.token == NOT:
                atSpan(`in`.offset):
                    op = identFromKW()
                    t = suiteOr(comparison())
                    PrefixOp(op, t)
            else: comparison()

        open def comparison(): Tree =
            """ Comparison  ::=  InfixExpr {CompOp (InfixExpr | Suite)}
                CompOp      ::=  '<' | '>' | '==' | '>=' | '<=' | '!=' | 'in' | 'not' 'in' | 'is' | 'is' 'not'
            """
            comparisonRest(infixExpr())

        open def comparisonRest(t: Tree): Tree =
            def compareWith(op: Ident) =
                t2 = suiteOr(infixExpr())
                comparisonRest(atSpan(startOffset(t))(InfixOp(t, op, t2)))

            match `in`.token:
            case IN: compareWith(identFromKW())
            case IS:
                if `in`.lookahead.token == NOT:
                    op =
                        atSpan(`in`.skipToken()):
                            `in`.nextToken()
                            Ident(nme.is_not)

                    compareWith(op)
                else: compareWith(identFromKW())
            case NOT:
                if `in`.lookahead.token == IN:
                    op =
                        atSpan(`in`.skipToken()):
                            `in`.nextToken()
                            Ident(nme.not_in)

                    compareWith(op)
                else: t
            case IDENTIFIER if symbolicCompareOperatorNames.contains(`in`.name.nn): compareWith(termIdent())
            case _: t

        open def infixExpr(): Tree =
            """  InfixExpr ::= PrefixExpr {op (PrefixExpr | Suite)}"""
            infixExprRest(prefixExpr())

        open def infixExprRest(t: Tree): Tree =
            infixOps(
                t,
                () => suiteOr(prefixExpr()),
                `in`.isOperator and not symbolicCompareOperatorNames.contains(`in`.name.nn)
            )

        # Comparison operators are handled in `comparisonRest`

        open val prefixExpr: () => Tree =
            """ PrefixExpr       ::= [PrefixOperator] SimpleExpr
                PrefixOperator   ::=  ‘-’ | ‘+’ | ‘~’
            """
            () =>
                if `in`.token == IDENTIFIER and prefixOpNames.contains(`in`.name.nn) and canStartExprTokens.contains(`in`.lookahead.token) and `in`.lookahead.lineOffset < 0:
                    if isNegatedNumber: simpleExprRest(literal())
                    else: atSpan(`in`.offset)(PrefixOp(termIdent(), simpleExpr()))
                else: simpleExpr()

        open def simpleExpr(): Tree =
            """ SimpleExpr    ::= SimpleRef
                               |  Self
                               |  Literal
                               |  interpolatedString(Expr)
                               |  '_'
                               |  ‘new’ [ConstrApp] [Module]
                               |  '(' [ExprsInParens] ')'
                               |  '(' [NamedExprsInParens] ')'
                               |  '[' [ListExpr] ']'
                               |  '{' [ListExpr] '}'
                               |  '{' [DictExpr] '}'
                               |  SimpleExpr '.' id
                               |  SimpleExpr '?'
                               |  SimpleExpr TypeArgs
                               |  SimpleExpr SuiteIfOuter
                               |  SimpleExpr Arguments
            """
            t =
                match `in`.token:
                case IDENTIFIER | BACKQUOTED_IDENT | SELF | SUPER:
                    if isNegatedNumber: literal() else: simpleRefOrSelf()
                case INTERPOLATIONID: interpolatedString(inPattern = False)
                case USCORE:
                    start = `in`.skipToken()
                    pname = WildcardParamName.fresh()
                    param = ValDef(pname, TypeTree(), EmptyTree).withFlags(SyntheticTermParam).withSpan(Span(start))
                    placeholderParams := param :: placeholderParams
                    atSpan(start)(Ident(pname))
                case NEW: newExpr()
                case LPAREN: atSpan(`in`.offset)(makeTupleOrParens(inParensWithCommas(exprsInParensOrBindings())))
                case LBRACKET: atSpan(`in`.offset)(CollectionLiteral(listExprOrTypeParams(LBRACKET), seq = True))
                case LBRACE: atSpan(`in`.offset)(CollectionLiteral(listExprOrTypeParams(LBRACE), seq = False))
                case _:
                    if isLiteral: literal()
                    else:
                        start = `in`.lastOffset
                        syntaxErrorOrIncomplete(IllegalStartSimpleExpr(tokenString(`in`.token).nn), expectedOffset)
                        errorTermTree(start)

            simpleExprRest(t)

        open def simpleExprRest(t: Tree): Tree =
            match `in`.token:
            case DOT:
                match t:
                case Number(n, _) if n(0) == c'-':
                    start = startOffset(t)
                    span = Span(start, `in`.lastOffset)
                    warning(IllegalLiteral(ambiguous = True), start)
                    unpatch(ctx.compilationUnit.source, span)
                    patch(span, s"({n})")
                case _: ()
                `in`.nextToken()
                simpleExprRest(selector(t))
            case LBRACKET: simpleExprRest(withMode(Mode.`None`)(typeArgsOpt(t)))
            case LPAREN:
                app = atSpan(startOffset(t), `in`.offset)(arguments(t))
                simpleExprRest(app)
            case _:
                if followingIsColonArg():
                    app = atSpan(startOffset(t), `in`.offset)(Apply(t, suite() :: Nil))
                    simpleExprRest(app)
                else if `in`.isIdent(nme.?): atSpan(startOffset(t))(simpleExprRest(PostfixOp(t, termIdent())))
                else: t

        open def exprsInParensOrBindings(): List[Tree] =
            """   ExprsInParens       ::=  ExprInParens {`,' ExprInParens}
                  NamedExprsInParens  ::=  NamedExprInParens {‘,’ NamedExprInParens}
                  NamedExprInParens   ::=  id '=' ExprInParens
                  FunParams           ::=  ‘(’ {Binding}_‘,’ ‘)’
            """
            if `in`.token == RPAREN: Nil
            else:
                parseExpr =
                    if `in`.isIdent and `in`.lookahead.token == EQUALS: named(exprInParens) else: exprInParens

                exprOrBinding =
                    () =>
                        if followingIsTermParam():
                            param = binding()
                            placeholderParams := param :: placeholderParams
                            # Add the binding to placeholderParams, so that we can check for
                            # leakage in checkPlaceholder
                            param
                        else: parseExpr()

                `in`.currentRegion.withCommasExpected(commaSeparated(exprOrBinding))

        open val exprInParens: () => Tree =
            """ ExprInParens ::= Expr [‘:’ (Type1  |  Annotation {Annotation})]"""
            () =>
                t = expr()
                if `in`.token == COLON and not `in`.lookahead.isAfterLineEnd:
                    atSpan(startOffset(t)):
                        `in`.nextToken()
                        if `in`.token == AT: annotations().foldLeft(t)(Annotated)
                        else:
                            tpt = type1()
                            if isLastPlaceholder(t):
                                val vd :: rest = placeholderParams.runtimeChecked
                                placeholderParams := cpy.ValDef(vd)(tpt = tpt).withSpan(vd.span.union(tpt.span)) :: rest
                            Typed(t, tpt)
                else: t

        open def arguments(fn: Tree): Tree =
            """ Arguments ::= ‘(’ ([{Argument}_','] | ‘using’ {Argument}_',') ‘)’"""
            atSpan(startOffset(fn)):
                inParensWithCommas:
                    if `in`.token == RPAREN: Apply(fn, Nil)
                    else if tryAccept(USING): Apply(fn, commaSeparated(argument)).setApplyKind(ApplyKind.Using)
                    else: Apply(fn, commaSeparated(argument))

        open def argumentss(fn: Tree): Tree =
            """ Argumentss ::= {Arguments}"""
            if `in`.token == LPAREN: argumentss(arguments(fn)) else: fn

        open def argument: () => Tree =
            """ Argument  ::=  [id '=']('*' SimpleExpr | ExprInParens [Generator])"""
            #[ `def` instead of `val` needed to silence the initialization checker ]# maybeNamed: () =>
                if followingIsPrefixSpread(): atSpan(`in`.offset)(PrefixOp(termIdent(), simpleExpr()))
                else:
                    t = exprInParens()
                    if `in`.token == FOR: generator(t) else: t

        open def newExpr(): Tree =
            """ SimpleExpr    ::=  ‘new’ [ConstrApp] [Module]"""
            start = `in`.skipToken()

            parents =
                if canStartTypeTokens.contains(`in`.token) and `in`.token != LBRACE: constrApp() :: Nil else: Nil

            match parents:
            case parent :: Nil if `in`.token != COLON:
                (if parent.isType: ensureApplied(wrapNew(parent, start)) else: parent).withSpan:
                    Span(start, `in`.lastOffset)
            case _:
                modul = moduleOpt(emptyConstructor, parents, stat(local = False))
                New(modul.withSpan(modul.span.withStart(start)))

        open val constrApp: () => Tree =
            """ ConstrApp  ::=  SimpleType {Arguments} {Annotation}
                Note: Annotations come after arguments so that the following is unambiguous

                  new Foo @ann (1, 2, 3)
            """
            () =>
                var t := simpleType()
                if `in`.token == LPAREN: t := argumentss(wrapNew(t, startOffset(t)))
                annotations().foldLeft(t)(Annotated)

        open def listExprOrTypeParams(lead: Token): List[Tree] =
            """ ListExpr  ::=  Expr ({',' Expr}  |  Generator)
                DictExpr  ::=  DictItem ({',' DictItem}  |  Generator)
                DictItem  ::=  Expr ':' Expr

                Parse a list, set, or dict expression. If start token `lead` is `[`
                also accept type parameters, but then require that the expression
                is followed by a `=>`.
            """
            var typeParamSeen := False

            elems =
                enclosedWithCommas(lead):
                    if `in`.token == lead + 1: Nil
                    else:
                        var parseElem: () => Tree :=
                            () =>
                                if lead == LBRACKET and followingIsTypeParam():
                                    typeParamSeen := True
                                    typeParam(ParamOwner.PolyFun)
                                else: `in`.currentRegion.withColonExpected(expr())

                        var elem := parseElem()
                        if lead == LBRACE and tryAccept(COLON):
                            elem := Thicket(elem, expr())
                            parseElem :=
                                () =>
                                    key = `in`.currentRegion.withColonExpected(expr())
                                    accept(COLON)
                                    Thicket(key, expr())
                        if `in`.token == COMMA: `in`.currentRegion.withCommasExpected(commaSeparatedRest(elem, parseElem))
                        else if `in`.token == FOR and not typeParamSeen: generator(elem) :: Nil
                        else: elem :: Nil

            if typeParamSeen and `in`.token != ARROW: syntaxError(ExpectedTokenButFound(ARROW, `in`.token))
            elems

        open def generator(t: Tree): PostfixFor =
            """ Generator         ::=  ForPrefix [GeneratorRest]
                GeneratorRest     ::=  Generator
                                    |  'if' OrExpr [GeneratorRest]
            """
            atSpan(`in`.offset):
                enumBuf = ListBuffer[Tree]()
                while `in`.token == FOR:
                    enumBuf += forPrefix()
                    while tryAccept(IF): enumBuf += orExpr()
                assert(enumBuf.nonEmpty)
                PostfixFor(t, enumBuf.toList)

        open def forPrefix(): GenFrom | GenAlias =
            """ ForPrefix  ::=  'for' ['case'] SinglePattern 'in' (OrExpr | Suite)
                             |  'for' SinglePattern '=' OrExpr
            """
            atSpan(accept(FOR)):
                checkMode = if tryAccept(CASE): GenCheckMode.FilterAlways else: GenCheckMode.Check
                pat = singlePattern()
                if `in`.token == EQUALS and checkMode == GenCheckMode.Check:
                    `in`.nextToken()
                    GenAlias(pat, orExpr())
                else:
                    accept(IN)
                    GenFrom(pat, suiteOr(orExpr()), checkMode)

        #[ -------- PATTERNS ------------------------------------------- ]#

        open def pattern(): Tree =
            """  Pattern     ::=  SinglePattern { ‘|’ SinglePattern }"""
            pat = singlePattern()
            if isIdent(nme.raw.BAR): atSpan(startOffset(pat))(Alternative(pat :: patternAlts())) else: pat

        open def patternAlts(): List[Tree] =
            if isIdent(nme.raw.BAR):
                `in`.nextToken()
                singlePattern() :: patternAlts()
            else: Nil

        open def singlePattern(): Tree =
            """ SinglePattern     ::=  InfixPattern ['as' id]"""
            pat = infixPattern()
            if `in`.token == AS:
                atSpan(startOffset(pat)):
                    `in`.nextToken()
                    As(pat, termIdent())
            else: pat

        open def infixPattern(): Tree =
            """  InfixPattern ::= SimplePattern {op SimplePattern}"""
            infixOps(simplePattern(), simplePattern, `in`.isOperator and not `in`.isIdent(nme.raw.BAR))

        open val simplePattern: () => Tree =
            """ SimplePattern    ::=  PatVar
                                  |   Literal
                                  |   Self
                                  |   interpolatedString(Pattern)
                                  |   `(' [Patterns | NamedPatterns] `)'
                                  |   '[' SplicePatterns ']'
                                  |   PathRef [TypeArgs] [PatternArguments]
                Patterns         ::=  {PatternInParens}_','
                PatternArguments ::=  '(' [SplicePatterns | NamedPatterns] ')'
                NamedPatterns    ::=  {NamedPattern}_','
                NamedPattern     ::=  id '=' PatternInParens
            """
            () =>
                match `in`.token:
                case IDENTIFIER | BACKQUOTED_IDENT | SUPER:
                    if isNegatedNumber: literal() else: constrPatternRest(pathRef())
                case SELF: dotSelectors(simpleRefOrSelf())
                case USCORE: wildcardIdent()
                case INTERPOLATIONID: interpolatedString(inPattern = True)
                case LPAREN:
                    atSpan(`in`.offset):
                        inParensWithCommas:
                            makeTupleOrParens:
                                if `in`.token == RPAREN: Nil
                                else:
                                    parseElem =
                                        if `in`.isIdent and `in`.lookahead.token == EQUALS: named(patternInParens) else: patternInParens

                                    commaSeparated(parseElem)
                case LBRACKET:
                    atSpan(`in`.offset)(inBracketsWithCommas(CollectionLiteral(splicePatterns(), seq = True)))
                case _:
                    if isLiteral: literal()
                    else:
                        start = `in`.lastOffset
                        syntaxErrorOrIncomplete(IllegalStartOfSimplePattern(), expectedOffset)
                        atSpan(Span(start, `in`.offset))(Ident(nme.WILDCARD))

        open def constrPatternRest(t: Tree): Tree =
            withMode(currentMode | Mode.Pattern)(patternArgumentsOpt(typeArgsOpt(t)))

        open def patVar(): Tree =
            """ PatVar           ::=  varid  |  `_'"""
            if `in`.token == USCORE: wildcardIdent()
            else if `in`.token == IDENTIFIER and `in`.name.nn.isVarPattern: termIdent()
            else:
                syntaxError(em"`*` must be followed by a pattern variable")
                atSpan(`in`.offset)(Ident(nme.WILDCARD))

        open val patternInParens: () => Tree =
            """ PatternInParens  ::=  Pattern
                                  |   ['witness'] PatVar ‘:’ Type
                                  |   [‘-’] numericLiteral ‘:’ Type
            """
            () =>
                if `in`.isIdent(nme.witness) and `in`.lookahead.isBoundName:
                    atSpan(`in`.offset):
                        givenMod = atSpan(`in`.skipToken())(Mod.Given())
                        typeTest(addMod(EmptyModifiers, givenMod))
                else if `in`.isBoundName and `in`.lookahead.token == COLON: typeTest(EmptyModifiers)
                else:
                    match pattern():
                    case (pat: Number) if `in`.token == COLON:
                        atSpan(startOffset(pat), `in`.skipToken())(Typed(pat, typ()))
                    case pat: pat

        open def typeTest(mods: Modifiers): Tree =
            """ TypeTest  ::=  PatVar ‘:’ Type"""
            start = `in`.offset

            name =
                if tryAccept(USCORE): if mods.`is`(Given): WildcardParamName.fresh() else: nme.WILDCARD
                else:
                    name = ident()
                    if not name.isVarPattern:
                        syntaxError(em"Pattern variable must start with lower-case letter or `_`", start)
                    name

            accept(COLON)
            typed = atSpan(start)(Typed(Ident(nme.WILDCARD), typ()))
            if name == nme.WILDCARD: typed else: atSpan(start)(Bind(name, typed)).withMods(mods)

        open def patternArgumentsOpt(t: Tree): Tree =
            """  PatternArguments ::=  '(' [SplicePatterns | NamedPatterns] ')'"""
            if `in`.token == LPAREN:
                atSpan(`in`.offset):
                    inParensWithCommas:
                        args =
                            if `in`.token == RPAREN: Nil
                            else if `in`.isIdent and `in`.lookahead.token == EQUALS: commaSeparated(named(patternInParens))
                            else: splicePatterns()

                        Apply(t, args)
            else: t

        open def splicePatterns(): List[Tree] =
            """ SplicePatterns   ::=  Patterns
                                   |   [Patterns ‘,’] ‘*’ PatVar [‘,’ Patterns]

                 In the actual implementation, we allow multi-splices and filter them out on
                 desugaring. So the actual parsing is for:

                SplicePatterns   ::=  {PatternInParens | ‘*’ PatVar}_','
            """
            parseArg =
                () =>
                    if followingIsPrefixSpread(): atSpan(`in`.offset)(PrefixOp(termIdent(), patVar()))
                    else: patternInParens()

            commaSeparated(parseArg)

        #[ -------- MODIFIERS and ANNOTATIONS ------------------------------------------- ]#

        private def modOfToken(tok: Int, name: Name): Mod | Null =
            match tok:
            case PRIVATE: Mod.Private()
            case IDENTIFIER:
                match name:
                case nme.ABSTRACTkw: Mod.Abstract()
                case nme.LAZYkw: Mod.Lazy()
                case nme.opaque: Mod.Opaque()
                case nme.OVERRIDEkw: Mod.Override()
                case nme.CASEkw: Mod.MagicCase()
                case nme.SEALEDkw: Mod.Sealed()
                case nme.open: Mod.Open()
                case nme.witness: Mod.Given()
                case nme.inline: Mod.Inline()
                case nme.transparent: Mod.Transparent()
                case nme.into: Mod.Into()
                case nme.erased: Mod.Erased()
                case nme.update: Mod.Update()
                case nme.consume: Mod.MagicConsume()
                case _: None
            case _: None

        private def normalize(mods: Modifiers): Modifiers =
            """ Drop `private' modifier when followed by a qualifier."""
            if mods.`is`(Private) and mods.hasPrivateWithin: mods &~ Private else: mods

        private def modifier(): Mod | Null =
            tok = `in`.token
            name = `in`.name
            mod = modOfToken(tok, name.nn)
            if mod != None: atSpan(`in`.skipToken())(mod) else: None

        private def addModifier(mods: Modifiers): Modifiers = addModifier(mods, modifier().nn)

        private def addModifier(mods: Modifiers, mod: Mod): Modifiers =
            if mods.isOneOf(mod.flags):
                syntaxError(RepeatedModifier(mod.flags.flagsString, source, mod.span), mod.span)
            addMod(mods, mod)

        open def addFlag(mods: Modifiers, flag: FlagSet): Modifiers =
            mods.withAddedFlags(flag, Span(`in`.offset))

        open def addMod(mods: Modifiers, mod: Mod): Modifiers = addFlag(mods, mod.flags).withAddedMod(mod)

        open def classQualifierOpt(mods: Modifiers): Modifiers =
            """ ClassQualifier ::= ‘[’ id ‘]’"""
            if `in`.token == LBRACKET: inBrackets(mods.withPrivateWithin(ident().toTypeName)) else: mods

        open def modifiers(allowed: FlagSet = ModifierFlags, start: Modifiers = EmptyModifiers): Modifiers =
            """ Modifier         ::=  AccessModifier
                                   |  LocalModifier
                                   |  ‘opaque’
                                   |  ‘override’
               AccessModifier    ::=  'private' [ClassQualifier]
               LocalModifier     ::=  'abstract'
                                   |  ‘sealed’
                                   |  ‘open’
                                   |  ‘witness’
                                   |  ‘inline’
                                   |  ‘transparent’
                                   |  'lazy'
                                   |  'into'
                                   |  ‘erased’
                                   |  ‘update’
                                   |  ‘consume’
               DefParamModifier  ::=  'inline'
                                   |  'erased'
                                   |  'consume'
               ClsParamModifier  ::=  AccessModifier
                                   |  ‘override’
                                   |  DefParamModifier
            """
            def isParamName(): Boolean = start.isOneOf(TermParamOrAccessor) and `in`.lookahead.token == COLON

            @tailrec def loop(mods: Modifiers): Modifiers =
                token = `in`.token
                mod = if isParamName(): None else: modOfToken(token, `in`.name.nn)
                if mod != None and mod.flags.isOneOf(allowed):
                    mods1 = addModifier(mods, atSpan(`in`.skipToken())(mod))
                    loop(if token == PRIVATE: classQualifierOpt(mods1) else: mods1)
                else if mod != None:
                    syntaxError(em"Modifier `{`in`.name.nn}` is not allowed at this position")
                    `in`.nextToken()
                    loop(mods)
                else if `in`.token == NEWLINE and (mods.hasFlags or mods.hasAnnotations):
                    # skip newlines between modifiers
                    `in`.nextToken()
                    loop(mods)
                else: mods

            normalize(loop(start))

        open def allowedMods(local: Boolean): FlagSet =
            if local: MagicLocalModifierFlags else: MagicModifierFlags

        open def wrapNew(tpt: Tree, start: Offset): Select =
            """ Wrap annotation or constructor in New(...).<init>"""
            atSpan(start)(Select(New(tpt), nme.CONSTRUCTOR))

        open def annot(): Tree =
            """ Annotation        ::=  `@' PathRef [TypeArgs] {Arguments}"""
            start = accept(AT)
            constr = convertToTypeId(pathRef())
            nu = wrapNew(withMode(Mode.Type)(typeArgsOpt(constr)), start)
            ensureApplied(argumentss(nu))

        open def annotations(skipNewLines: Boolean = False): List[Tree] =
            if skipNewLines: newLineOptWhenFollowedBy(AT)
            if `in`.token == AT: annot() :: annotations(skipNewLines) else: Nil

        open def annotsAsMods(skipNewLines: Boolean = False): Modifiers =
            EmptyModifiers.withAnnotations(annotations(skipNewLines))

        open def defAnnotsMods(allowed: FlagSet): Modifiers =
            modifiers(allowed, start = annotsAsMods(skipNewLines = True))

        #[ -------- PARAMETERS ------------------------------------------- ]#

        open def typeParamsOpt(paramOwner: ParamOwner): List[TypeDef] =
            """ TypeParams        ::=  ‘[’ TypeParam {‘,’ TypeParam} ‘]’
                TypeParam         ::=  {Annotation} [‘+’ | ‘-’] id [`^`] TypeAndCtxBounds ['=' Type]
            """
            if `in`.token == LBRACKET: inBracketsWithCommas(commaSeparated(() => typeParam(paramOwner)))
            else: Nil

        open def typeParam(paramOwner: ParamOwner): TypeDef =
            start = `in`.offset
            var mods := annotsAsMods() | Param
            if paramOwner.isClass: mods |= PrivateLocal

            variance =
                if isIdent(nme.raw.PLUS): Covariant
                else if `in`.isIdent(nme.raw.MINUS): Contravariant
                else: EmptyFlags

            if not variance.isEmpty:
                if paramOwner.acceptsVariance: mods |= variance
                else: syntaxError(em"no `+/-` variance annotation allowed here")
                `in`.nextToken()
            atNameSpan(start):
                name = ident().toTypeName
                isCap = hatOpt()

                bounds =
                    match typeAndCtxBounds(name):
                    case (bounds: TypeBoundsTree): bounds
                    case (bounds: ContextBounds) if paramOwner.acceptsCtxBounds: bounds
                    case ContextBounds(bounds, cxBounds):
                        for cbound in cxBounds: report.error(IllegalContextBounds(), cbound.srcPos)
                        bounds

                res = TypeDef(name, bounds).withMods(mods)
                if isCap:
                    res.pushAttachment(CaptureVar, ())
                    # putting the attachment here as well makes post-processing in the typer easier
                    bounds.pushAttachment(CaptureVar, ())
                # TODO parse type parameter defaults
                res

        open def hatOpt(): Boolean =
            """ hatOpt  ::=  ['^']"""
            if isIdent(nme.UPARROW):
                `in`.nextToken()
                True
            else: False

        open def termParams(paramOwner: ParamOwner, numLeadParams: Int, #[ number of parameters preceding this clause ]# firstClause: Boolean = False): List[ValDef] =  # clause is the first in regular list of clauses
            """ DefParams         ::=  '(' {DefParam}_',' ')'  |  UsingParams
                ClsParams         ::=  '(' {ClsParam}_',' ')'
                                    |  '(' 'using' (ContextTypes | {ClsParam}_',') ')'
                ConstrParams      ::=  DefParams  |  UsingParams
                UsingParams       ::=  '(' 'using' (ContextTypes | {DefParam}_',') ')'

                DefParam          ::=  {Annotation} {DefParamModifier} Param
                ClsParam          ::=  {Annotation} {ClsParamModifier} ['val' | 'var'] Param
                Param             ::=  id ':' ParamTypeSpread ['=' Expr]
            """
            inParensWithCommas:
                var paramMods := EmptyModifiers
                if `in`.token == USING:
                    paramMods := addMod(paramMods, atSpan(`in`.skipToken())(Mod.Given()))
                    if `in`.token == RPAREN: syntaxError(em"`using` must be followed by a parameter")

                def param(): ValDef =
                    start = `in`.offset
                    var mods := paramMods.withAnnotations(annotations(skipNewLines = True))
                    if paramOwner.isClass:
                        mods := modifiers(MagicClsParamModifierFlags, mods | ParamAccessor)
                        if `in`.token == VAL: `in`.nextToken()  # TODO: in a case class mark somehow that this is tracked
                        else if `in`.token == VAR: mods := addMod(mods, atSpan(`in`.skipToken())(Mod.Var()))
                        else if not (firstClause and paramOwner == ParamOwner.CaseClass): mods |= PrivateLocal
                    else: mods := modifiers(MagicDefParamModifierFlags, mods | Param)
                    atNameSpan(start):
                        name = ident()
                        accept(COLON)
                        tpt = paramTypeSpread()
                        default = if tryAccept(EQUALS): expr() else: EmptyTree
                        if paramMods.mods.nonEmpty: paramMods := paramMods.withMods(Nil)  # keep only flags, so that parameter positions don't overlap
                        ValDef(name, tpt, default).withMods(mods)
                end param

                if `in`.token == RPAREN: Nil
                else:
                    paramsAreNamed =
                        not paramMods.`is`(Given) or `in`.token.matchWith:
                            case AT | PRIVATE | VAL | VAR: True
                            case IDENTIFIER | BACKQUOTED_IDENT: paramModifierNames.contains(`in`.name.nn) or `in`.lookahead.token == COLON
                            case _: False

                    params =
                        if paramsAreNamed: commaSeparated(() => param())
                        else: contextTypes(paramOwner, numLeadParams, paramMods)

                    checkVarArgsRules(params)
                    params
        end termParams

        # TODO: check at desugar?
        open def checkVarArgsRules(vparams: List[ValDef]): Unit =
            match vparams:
            case Nil: ()
            case vparam :: rest:
                match vparam.tpt:
                case PrefixOp(op, _) if op.name == tpnme.raw.STAR:
                    if vparam.mods.isOneOf(GivenOrImplicit):
                        syntaxError(VarArgsParamCannotBeGiven(vparam.mods.`is`(Given)), vparam.tpt.span)
                    if rest.nonEmpty: syntaxError(VarArgsParamMustComeLast(), vparam.tpt.span)
                case _: ()
                checkVarArgsRules(rest)

        open def termParamss(paramOwner: ParamOwner, numLeadParams: Int = 0): List[List[ValDef]] =
            """ {ClsParams}  or  {DefParams},  depending on `paramOwner`

                @return  The parameter definitions
            """
            paramClauses(paramOwner, numLeadParams, typeParamsOK = False).asInstanceOf[List[List[ValDef]]]

        open def paramClauses(paramOwner: ParamOwner, numLeadParams: Int = 0, typeParamsOK: Boolean = True): List[ParamClause] =
            """ {ClsParams}  or  {DefParams}/{TypeParams},  depending on `paramOwner`"""
            def recur(numLeadParams: Int, firstClause: Boolean): List[ParamClause] =
                newLineOptWhenFollowedBy(LPAREN)
                if `in`.token == LPAREN:
                    params = termParams(paramOwner, numLeadParams, firstClause)
                    params :: recur(numLeadParams + params.length, firstClause = False)
                else if typeParamsOK and `in`.token == LBRACKET:
                    typeParamsOpt(paramOwner) :: recur(numLeadParams, firstClause)
                else: Nil

            recur(numLeadParams, firstClause = True)

        open def paramType(): Tree = paramTypeOf(typ)
        """ ParamType        ::=  [Arrow] Type
            ParamTypeSpread  ::=  [Arrow] TypeSpread
        """

        open def paramTypeSpread(): Tree = paramTypeOf(typeSpread)

        open def paramTypeOf(parseCore: () => Tree): Tree =
            if `in`.token == ARROW or `in`.token == THINARROW:
                isImpure = `in`.token == ARROW
                atSpan(`in`.skipToken()):
                    if isImpure: ImpureByNameTypeTree(parseCore()) else: ByNameTypeTree(capturesAndResult(parseCore))
            else: parseCore()

        open def paramTypeOrBounds(): Tree =
            """ ParamTypeOrBounds ::=  ParamType | (‘?’ | '_') TypeBounds"""
            if (`in`.token == USCORE or isIdent(nme.?)) and not `in`.lookahead.isOperator: typeOrBounds()
            else: paramTypeOf(typ)

        open def typeSpread(): Tree =
            """ TypeSpread  ::=  ['*'] Type"""
            if followingIsPrefixSpread(): atSpan(`in`.offset)(PrefixOp(typeIdent(), typ())) else: typ()

        open def contextTypes(paramOwner: ParamOwner, numLeadParams: Int, impliedMods: Modifiers): List[ValDef] =
            """ ContextTypes   ::=  {ParamType}_','"""
            typesToParams(commaSeparated(paramType), paramOwner, numLeadParams, impliedMods)

        open def binding(): ValDef =
            """  Binding         ::=  '_' [':' Type]
                                   |  ['erased'] id [':' ParamType]
            """
            atSpan(`in`.offset):
                mods1 = modifiers(allowed = Erased)
                isBackquoted = `in`.token == BACKQUOTED_IDENT
                name = boundName()
                tpt = if tryAccept(COLON): paramType() else: TypeTree().withSpan(Span(`in`.lastOffset))
                param = makeParameter(name, tpt, mods1)
                if isBackquoted: param.pushAttachment(Backquoted, ())
                param

        open def typeAndCtxBounds(pname: TypeName): Tree =
            """ TypeAndCtxBounds  ::=  TypeBounds [':' ContextBounds]"""
            t = typeBounds()
            cbs = contextBoundsOpt(pname)
            if cbs.isEmpty: t else: atSpan((t.span `union` cbs.head.span).start)(ContextBounds(t, cbs))

        open def contextBoundsOpt(pname: TypeName): List[Tree] =
            """ [':' ContextBounds]
                ContextBounds     ::=  ContextBound
                                    |  '(' ContextBound {',' ContextBound} ')'
            """
            if tryAccept(COLON):
                if `in`.token == LPAREN: inParensWithCommas(commaSeparated(() => contextBound(pname)))
                else: contextBound(pname) :: Nil
            else: Nil

        open def contextBound(pname: TypeName): Tree =
            """ ContextBound      ::=  Type [`as` id]"""
            t = typ()
            atSpan(startOffset(t)):
                val (isBackquoted, ownName) =
                    if tryAccept(AS): (`in`.token == BACKQUOTED_IDENT, ident()) else: (False, EmptyTermName)
                bound = ContextBoundTypeTree(t, pname, ownName)
                if isBackquoted: bound.pushAttachment(Backquoted, ())
                bound

        #[ -------- DEFS ------------------------------------------- ]#

        open def finalizeDef(md: MemberDef, mods: Modifiers): md.ThisTree[Untyped] =
            retrieveDocString(md.withMods(mods)).asInstanceOf[md.ThisTree[Untyped]]

        open def retrieveDocString(md: MemberDef): MemberDef =
            match md:
            case (md: ValOrDefDef):
                match md.rhs:
                case Block((Literal(Constant(str: String)) as lit) :: rest, expr):
                    rhs1 = if rest.isEmpty: expr else: cpy.Block(md.rhs)(rest, expr)

                    md1 =
                        match md:
                        case (md: ValDef): cpy.ValDef(md)(rhs = rhs1)
                        case (md: DefDef): cpy.DefDef(md)(rhs = rhs1)

                    md1.setComment(Some(Comment(lit.span, str)))
                case _: md
            case TypeDef(name, impl: Template) as md:
                match impl.body:
                case (Literal(Constant(str: String)) as lit) :: rest:
                    cpy.TypeDef(md)(name, cpy.Template(impl)(body = rest)).setComment(Some(Comment(lit.span, str)))
                case _: md
            case ModuleDef(name, impl) as md:
                match impl.body:
                case (Literal(Constant(str: String)) as lit) :: rest:
                    cpy.ModuleDef(md)(name, cpy.Template(impl)(body = rest)).setComment(Some(Comment(lit.span, str)))
                case _: md
            case md: md

        open def defOrDcl(start: Offset, mods: Modifiers): Tree =
            """ Dcl       ::=  val ValDcl
                            |  var ValDcl
                            |  def DefDcl
                            |  type TypeDef
                Def       ::=  val ValDef
                            |  var VarDef
                            |  def DefDef
                            |  type TypeDef
                            |  ['case'] ‘class’ ClassDef
                            |  ['case'] ‘object’ ObjectDef
                            |  ‘trait’ ClassDef
                            |  ‘enum’ EnumDef
            """
            match `in`.token:
            case VAL:
                `in`.nextToken()
                valDefOrDcl(start, mods)
            case VAR:
                mod = atSpan(`in`.skipToken())(Mod.Var())
                valDefOrDcl(start, addMod(mods, mod))
            case DEF:
                `in`.nextToken()
                defDefOrDcl(start, mods)
            case TYPE:
                `in`.nextToken()
                typeDef(start, mods)
            case CLASS:
                `in`.nextToken()
                classDef(start, mods)
            case TRAIT:
                `in`.nextToken()
                classDef(start, mods | Trait)
            case OBJECT:
                `in`.nextToken()
                objectDef(start, mods | Module)
            case ENUM:
                `in`.nextToken()
                enumDef(start, mods | Enum)
            case _:
                syntaxErrorOrIncomplete(ExpectedStartOfTopLevelDefinition())
                EmptyTree

        open def valDefOrDcl(start: Offset, mods: Modifiers): Tree =
            """ ValDef        ::=  BoundName [‘:’ Type] ‘=’ Expr
                                |  SinglePattern ‘=’ Expr
                VarDef        ::=  BoundName [‘:’ Type] ‘:=’ Expr
                                |  SinglePattern ‘:=’ Expr
                ValDcl        ::=  id ':' Type
                SimpleValDef  ::=  BoundName '=' Expr
            """
            def initializer(): Tree =
                expected = if mods.`is`(Mutable): ASSIGN else: EQUALS
                if `in`.token != expected: syntaxError(ExpectedTokenButFound(expected, `in`.token), expectedOffset)
                if `in`.token == ASSIGN or `in`.token == EQUALS:
                    `in`.nextToken()
                    expr()
                else: EmptyTree

            atNameSpan[Tree](start):
                if (`in`.isIdent or `in`.token == USCORE) and BitSet(COLON, EQUALS, ASSIGN).contains(`in`.lookahead.token):
                    name = boundName()
                    tpt = if tryAccept(COLON): typ() else: emptyTypeTree()

                    rhs =
                        if name.`is`(WildcardParamName) or `in`.token == ASSIGN or `in`.token == EQUALS: initializer()
                        else: EmptyTree

                    finalizeDef(ValDef(name, tpt, rhs), mods)
                else: PatDef(mods, singlePattern() :: Nil, EmptyTree, initializer())
        end valDefOrDcl

        open def defDefOrDcl(start: Offset, mods: Modifiers, numLeadParams: Int = 0): DefDef =
            """ DefDef        ::=  id {[nl] DefParamClause} DefDefResult
                DefDcl        ::=  id {[nl] DefParamClause} ‘:’ Type
                DefDefResult  ::=  [':' Type] ‘=’ Expr
                                |  ':' INDENT Block DEDENT
            """
            atNameSpan(start):
                name = ident()
                paramss = paramClauses(ParamOwner.Def, numLeadParams)
                def rhsOpt() = if tryAccept(EQUALS): expr() else: EmptyTree
                checkOneOf(COLON, EQUALS)
                val (tpt, rhs) =
                    if `in`.token == COLON:
                        `in`.nextToken()
                        if `in`.token == INDENT: (emptyTypeTree(), indented(block())) else: (typ(), rhsOpt())
                    else: (emptyTypeTree(), rhsOpt())
                ddef = DefDef(name, paramss, tpt, rhs)
                finalizeDef(ddef, addFlag(mods, Method))

        open def typeDef(start: Offset, mods: Modifiers): Tree =
            """ TypeDef    ::=  id [TypeParams | '^'] TypeAndCtxBounds [‘=’ Type]"""
            atNameSpan(start):
                name = ident().toTypeName
                isCapDef = hatOpt()
                tparams = if isCapDef: Nil else: typeParamsOpt(ParamOwner.Type)

                def makeTypeDef(rhs: Tree): Tree =
                    rhs1 = lambdaAbstract(tparams, rhs)
                    tdef = TypeDef(name, rhs1)
                    if isCapDef:
                        tdef.pushAttachment(CaptureVar, ())
                        # putting the attachment here as well makes post-processing in the typer easier
                        rhs.pushAttachment(CaptureVar, ())
                    finalizeDef(tdef, mods)

                def finishAfterBounds(bounds: Tree) =
                    if `in`.token == EQUALS:
                        eqOffset = `in`.skipToken()
                        var rhs := typ()
                        match bounds:
                        case (bounds: TypeBoundsTree):
                            match rhs:
                            case (mtt: MatchTypeTree):
                                match bounds:
                                case TypeBoundsTree(EmptyTree, upper, _): rhs := MatchTypeTree(upper, mtt.selector, mtt.cases)
                                case _: syntaxError(em"cannot combine lower bound and match type alias", eqOffset)
                            case _:
                                if mods.`is`(Opaque): rhs := TypeBoundsTree(bounds.lo, bounds.hi, rhs)
                                else: syntaxError(em"cannot combine bound and alias", eqOffset)
                            makeTypeDef(rhs)
                        case (bounds: ContextBounds):
                            syntaxError(em"cannot combine context bound and alias", eqOffset)
                            makeTypeDef(rhs)
                    else: makeTypeDef(bounds)

                match `in`.token:
                case EQUALS:
                    `in`.nextToken()
                    makeTypeDef(typ())
                case SUBTYPE | SUPERTYPE: finishAfterBounds(typeAndCtxBounds(name))
                case COLON | SEMI | NEWLINE | COMMA | RBRACE | DEDENT | EOF:
                    finishAfterBounds(typeAndCtxBounds(name))
                case _:
                    accept(EQUALS)
                    makeTypeDef(TypeBoundsTree(EmptyTree, EmptyTree))
        end typeDef

        open def classDef(start: Offset, mods: Modifiers): TypeDef =
            """ ClassDef ::= id ClassConstr [Extends] [Module]"""
            atNameSpan(start):
                name = ident().toTypeName
                constr = classConstr(if mods.`is`(Case): ParamOwner.CaseClass else: ParamOwner.Class)
                modul = extendsAndModuleOpt(constr, stat(local = False))
                finalizeDef(TypeDef(name, modul), mods)

        open def objectDef(start: Offset, mods: Modifiers): ModuleDef =
            """ ObjectDef       ::= id [Extends] [Module]"""
            atNameSpan(start):
                name = ident()
                modul = extendsAndModuleOpt(emptyConstructor, stat(local = False))
                finalizeDef(ModuleDef(name, modul), mods)

        open def enumDef(start: Offset, mods: Modifiers): TypeDef =
            """  EnumDef ::=  id ClassConstr [Extends] EnumModule"""
            atNameSpan(start):
                nameOffset = `in`.offset
                clsName = ident().toTypeName
                constr = classConstr(ParamOwner.Class)
                modul = extendsAndModuleOpt(constr, enumStat)
                if modul.body.isEmpty: syntaxError(em"enum cannot have empty body", nameOffset)
                finalizeDef(TypeDef(clsName, modul), mods)

        open def classConstr(paramOwner: ParamOwner): DefDef =
            """ ClassConstr ::= [TypeParams] {[nl] ClsParams}"""
            atSpan(`in`.lastOffset):
                tparams = typeParamsOpt(paramOwner)
                vparamss = termParamss(paramOwner)
                makeConstructor(tparams, vparamss)

        open def extendsClause(): List[Tree] =
            """ Extends  ::=  `extends' {ConstrApp}_','}"""
            if tryAccept(EXTENDS): commaSeparated(constrApp) else: Nil

        #[ -------- STATEMENTS ------------------------------------------- ]#

        open def stat(local: Boolean)(stats: ListBuffer[Tree]): Unit =
            """ CommonStat  ::=  Import
                              |  Extension
                              |  EndMarker
                              |  Docstring
                              |  SimpleValDef
                              |  Expr
                BlockStat   ::=  CommonStat
                              |  {Annotation [nl]} {LocalModifier} Def
                              |  'if' Check
                              |  'break'
                              |  'continue'
                ModuleStat  ::=  CommonStat
                              |  {Annotation [nl]} {Modifier} (Def | Dcl)
                              |  Export
                              |  ‘uses’ {UseRef}_‘,’
                              |  'val' SelfDef
                              |  'derive' {QualId}_‘,’
            """
            match `in`.token:
            case IMPORT | FROM:
                allowed = if local: BitSet(IMPORT) else: BitSet(IMPORT, EXPORT)
                stats += importOrExportClause(allowed)
            case EXPORT: syntaxErrorOrIncomplete(em"exports have the form `from p export x`")
            case EXTENSION:
                ext = extensionDef(local)
                stats += ext
                if local: rejectDcl(ext)
            case IDENTIFIER | BACKQUOTED_IDENT if `in`.isEndMarker: endMarker(stats)
            case BREAK if local: stats += atSpan(`in`.skipToken())(Break())
            case CONTINUE if local: stats += atSpan(`in`.skipToken())(Continue())
            case IF if local: stats += conditional(`in`.offset, If, canOmitThen = True)
            case DERIVE if not local:
                stats += atSpan(`in`.skipToken())(Derive(commaSeparated(() => convertToTypeId(qualId()))))
            case USES if not local:
                `in`.nextToken()
                stats ++= commaSeparated(useRef)
            case VAL if `in`.lookahead.token == SELF:
                if local: syntaxError(em"No self definition allowed here")
                stats += selfDef(`in`.skipToken())
            case _:
                if isDefIntro:
                    dfn = defOrDcl(`in`.offset, defAnnotsMods(allowedMods(local)))
                    stats += dfn
                    if local: rejectDcl(dfn)
                else if `in`.isBoundName and (`in`.lookahead.token == EQUALS):
                    mods = if local: EmptyModifiers else: EmptyModifiers | PrivateLocal
                    stats += valDefOrDcl(`in`.offset, mods)
                else:
                    t = expr()
                    # In a block, a string literal in last position is the block's result,
                    # not a docstring.
                    atStatEnd = `in`.isStatSep or not local and (`in`.token == DEDENT or `in`.token == EOF)
                    if not (atStatEnd and stats.nonEmpty and addTrailingDocstring(stats.last, t)): stats += t

        open def rejectDcl(t: Tree): Unit =
            match t:
            case (t: ValOrDefDef) if t.rhs.isEmpty: syntaxError(em"'=' expected", t.span.end)
            case ExtMethods(_, ts): ts.foreach(rejectDcl)
            case _: ()

        open def useRef(): UseRef =
            """ UseRef            ::=  CapRef [‘initially’]"""
            ref = capRef()
            if isIdent(nme.initially): atSpan(`in`.skipToken())(UseRef(ref, initially = True))
            else: UseRef(ref, initially = False)

        open def selfDef(start: Offset): ValDef =
            """ SelfDef  ::=  'self' ':' Type"""
            atSpan(start, `in`.offset):
                accept(SELF)
                accept(COLON)
                ValDef(nme._self_, typ(), EmptyTree)

        type ImportConstr = (Tree, List[ImportSelector]) => ImportOrExport

        open def importOrExportClause(allowed: TokenSet): Tree =
            """ Import       ::=  ‘from’ ImportSource 'import' ImportSelectors
                               |  'import' QualId Renaming
                Export       ::=  ‘from’ ImportSource 'export' ImportSelectors
                ImportSource ::=  Singleton  |  '.' QualId
            """
            def checkAllowed() =
                if not allowed.contains(`in`.token): syntaxError(em"No {showToken(`in`.token)} allowed here")

            atSpan(`in`.offset):
                if `in`.token == FROM:
                    `in`.nextToken()

                    source =
                        # Relative sources `.p` are represented as selections from EmptyTree.
                        if `in`.token == DOT: dotSelectors(EmptyTree) else: singleton()

                    val constr: ImportConstr = if `in`.token == EXPORT: Export(_, _) else: Import(_, _)

                    sels =
                        if checkOneOf(IMPORT, EXPORT):
                            checkAllowed()
                            `in`.nextToken()
                            importSelectors()
                        else: Nil

                    mkImport(source, sels, constr)
                else:
                    # import p.a as b  is represented as   Import(p, [ImportSelector(a, b)])
                    # import a as b    is represented as   Import(EmptyTree, [ImportSelector(a, b)])
                    checkAllowed()
                    accept(IMPORT)
                    source = qualId()
                    renamed = renaming()
                    match source:
                    case Select(qual, name):
                        # The point of a Select is the start of its name token, including any backquote
                        nameSpan = Span(source.span.point, source.span.end)
                        imported = Ident(name).withSpan(nameSpan).copyBackquotedFrom(source)
                        mkImport(qual, ImportSelector(imported, renamed) :: Nil, Import(_, _))
                    case (source: Ident): mkImport(EmptyTree, ImportSelector(source, renamed) :: Nil, Import(_, _))

        open def importSelectors(): List[ImportSelector] =
            """ ImportSelectors   ::=  {id Renaming ','} (id Renaming | '*' | ['*' ','] 'witness' '*')"""
            if `in`.isIdent(nme.raw.STAR):
                atSpan(`in`.offset)(ImportSelector(wildcardIdent())) :: witnessSelectors()
            else if `in`.isIdent(nme.witness) and `in`.lookahead.isIdent(nme.raw.STAR): witnessSelector() :: Nil
            else:
                sel = atSpan(`in`.offset)(ImportSelector(termIdent(), renaming()))
                if tryAccept(COMMA): sel :: importSelectors() else: sel :: Nil

        open def witnessSelector(): ImportSelector =
            atSpan(accept(nme.witness)):
                accept(nme.raw.STAR)
                ImportSelector(Ident(nme.EMPTY), EmptyTree)

        open def witnessSelectors(): List[ImportSelector] =
            if tryAccept(COMMA): witnessSelector() :: Nil else: Nil

        open def renaming(): Tree =
            """ Renaming  ::=  ['as' BoundName]"""
            if tryAccept(AS): if `in`.token == USCORE: wildcardIdent() else: termIdent() else: EmptyTree

        open def mkImport(source: Tree, selectors: List[ImportSelector], constr: ImportConstr): ImportOrExport =
            """ Create an import node and handle source version imports"""
            imp = constr(source, selectors)
            match languageImport(source):
            case Some(prefix):
                match imp:
                case (imp: Import):
                    `in`.languageImportContext := `in`.languageImportContext.importContext(imp, NoSymbol)
                case _: syntaxError(em"cannot export from `language` module", imp.span)
                handleLanguageImport(prefix, selectors)
            case `None`: ()
            imp

        open def handleLanguageImport(prefix: TermName, selectors: List[ImportSelector]): Unit =
            """ Check validity of language import and possibly update source version."""
            for case ImportSelector(Ident(imported) as id, EmptyTree, _) in selectors:
                if Feature.handleGlobalLanguageImport(prefix, imported) and not `in`.currentRegion.isOutermost:
                    syntaxError(em"this language import is only allowed at the toplevel", id.span)
                if allSourceVersionNames.contains(imported) and prefix.isEmpty:
                    if not `in`.currentRegion.isOutermost:
                        syntaxError(em"source version import is only allowed at the toplevel", id.span)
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
                    else:
                        sourceVersion = SourceVersion.valueOf(imported.toString)
                        match ctx.compilationUnit.sourceVersion:
                        case Some(existing) if existing != sourceVersion:
                            syntaxError(em"conflicting source version import: {existing} and {sourceVersion}", id.span)
                        case _: ctx.compilationUnit.sourceVersion := Some(sourceVersion)

        open def extensionDef(local: Boolean): ExtMethods =
            """ Extension  ::=  ‘extension’ [TypeParams] {UsingParams}
                                ‘(’ DefParam ‘)’ {UsingParams} ExtMethods
                ExtMethods  ::=  ExtMethod | ':' INDENT {ExtMethod}_semi DEDENT
            """
            def badParam() = syntaxError(em"extension clause needs exactly one regular parameter")
            atSpan(`in`.skipToken()):
                tparams = typeParamsOpt(ParamOwner.ExtensionClause)
                leadParamss = ListBuffer[List[ValDef]]()
                def numLeadParams = leadParamss.map(_.length).sum
                var extParams := termParams(ParamOwner.ExtensionClause, numLeadParams)
                leadParamss += extParams
                while isUsingClause(extParams):
                    extParams := termParams(ParamOwner.ExtensionClause, numLeadParams)
                    leadParamss += extParams
                if extParams.length != 1: badParam()
                while `in`.token == LPAREN:
                    extParams = termParams(ParamOwner.ExtensionClause, numLeadParams)
                    leadParamss += extParams
                    if not isUsingClause(extParams): badParam()

                def addExtMethod(stats: ListBuffer[Tree]) =
                    if `in`.isEndMarker: endMarker(stats)
                    else if `in`.token == STRINGLIT:
                        # accept a string literal if it is a trailing doc string
                        start = `in`.offset
                        size = stats.size
                        stat(local = False)(stats)
                        if stats.size > size: syntaxError(em"No string literal allowed here", start)
                    else: stats += extMethod(local, numLeadParams)

                methods =
                    if tryAccept(COLON): indented(statSeq(addExtMethod(_), "extension method"))
                    else: extMethod(local, numLeadParams) :: Nil

                ExtMethods(joinParams(tparams, leadParamss.toList), methods)

        open def extMethod(local: Boolean, numLeadParams: Int): Tree =
            """ ExtMethod  ::=  {Annotation [nl]} {Modifier} ‘def’ (DefDef | DefDcl)
                                [nl EndMarker | semi DocString]
                             |  Export
            """
            if `in`.token == FROM: importOrExportClause(allowed = BitSet(EXPORT))
            else:
                start = `in`.offset
                mods = defAnnotsMods(allowedMods(local))
                accept(DEF)
                defDefOrDcl(start, mods, numLeadParams)

        open def endMarker(stats: ListBuffer[Tree]): Unit =
            """ EndMarker  ::=  'end' id"""
            start = `in`.skipToken()
            match stats.lastOption:
            # unlike isIdent(...) works also for backquoted
            case Some(last: MemberDef):
                if `in`.isIdent and `in`.name.nn == last.name.toTermName:
                    if last.hasEndMarker: syntaxError(em"duplicate end marker") else: last.withEndMarker()
                    last.span := last.span.withEnd(`in`.lastCharOffset)
                    `in`.nextToken()
                else:
                    syntaxError(em"misaligned end marker - {last.name} expected")
                    accept(IDENTIFIER)
            case _:
                syntaxError(
                    em"misaligned end marker - does not follow a definition",
                    Span(start, `in`.lastCharOffset)
                )
                accept(IDENTIFIER)

        open def addTrailingDocstring(stat: Tree, follow: Tree): Boolean =
            """ Docstring  ::=  stringLiteral"""
            match stat:
            case (stat: MemberDef) if stat.rawComment.isEmpty:
                match follow:
                case Literal(Constant(str: String)):
                    stat.setComment(Some(Comment(follow.span, str)))
                    True
                case _: False
            case _: False

        open def enumStat(stats: ListBuffer[Tree]): Unit =
            """ EnumStat      ::=  ModuleStat
                                |  {Annotation [nl]} {Modifier} EnumCase
            """
            def isSelfDef = `in`.token == VAL and `in`.lookahead.token == SELF
            if isDefIntro and not isSelfDef:
                start = `in`.offset
                mods = defAnnotsMods(MagicModifierFlags)
                stats += (if `in`.token == CASE: enumCase(start, mods) else: defOrDcl(start, mods))
            else if `in`.token == CASE: stats += enumCase(`in`.offset, EmptyModifiers)
            else: stat(local = False)(stats)

        open def enumCase(start: Offset, mods: Modifiers): DefTree =
            """ EnumCase ::= ‘case’ id ClassConstr [‘extends’ {ConstrApp}_',']
                          |  'case' {id}_','
            """
            mods1 = mods | EnumCase
            accept(CASE)
            atNameSpan(start):
                if `in`.isIdent and `in`.lookahead.token == COMMA:
                    ids = commaSeparated(termIdent)
                    PatDef(mods1, ids, TypeTree(), EmptyTree)
                else:
                    name = ident()

                    caseDef =
                        if BitSet(LBRACKET, LPAREN).contains(`in`.token):
                            constr = classConstr(ParamOwner.CaseClass)
                            TypeDef(name.toTypeName, caseModule(constr))
                        else: ModuleDef(name, caseModule(emptyConstructor))

                    finalizeDef(caseDef, mods1)

        open def caseModule(constr: DefDef): Template =
            Template(constr, extendsClause(), Nil, EmptyValDef, Nil)

        #[ ---------- SCOPES ------------------------------- ]#

        open def statSeq(stat: ListBuffer[Tree] => Unit, statKind: String = "statement"): List[Tree] =
            checkNoEscapingPlaceholders:
                stats = new ListBuffer[Tree]
                while:
                    prevSize = stats.size
                    stat(stats)
                    statSepOrEnd(stats, noPrevStat = stats.size == prevSize, statKind)
                : ()
                stats.toList

        open def statSepOrEnd(stats: ListBuffer[Tree], noPrevStat: Boolean, statKind: String = "statement"): Boolean =
            """ [semi]

                Parse statement separators, in grammar. Ensure that there is at least
                one statement separator unless the next token terminates a statement sequence.
                @param   stats      the statements parsed so far
                @param   noPrevStat true if there was no immediately preceding statement parsed
                @param   statKind   a string indicating what kind of statement is parsed
                @return  true if the statement sequence continues, false if it terminates.
            """
            `in`.observeDedented()
            continues = `in`.isStatSep
            if continues:
                while:
                    `in`.nextToken()
                    `in`.isStatSep
                : ()
            else if not canEndStatSeqTokens.contains(`in`.token):
                found = `in`.token
                statFollows = mustStartStatTokens.contains(found)

                extra =
                    if `in`.isOperator and Tokens.canStartExprTokens.contains(`in`.lookahead.token):
                        " - did you intend to apply an infix operator? If so, wrap the right operand in parentheses or in a block."
                    else: ""

                syntaxError:
                    if noPrevStat: IllegalStartOfStatement(statKind, isModifier, statFollows)
                    else: em"end of {statKind} expected but {showToken(found)} found{extra}"
                if not statFollows:
                    `in`.nextToken()  # needed to ensure progress; otherwise we might cycle forever
                    skip()
            continues

        open def block(): Tree =
            """ Block ::=  {BlockStat}_{semi}  |  CaseClauses"""
            atSpan(`in`.offset):
                if `in`.token == CASE: Match(EmptyTree, caseClauses(() => caseClause()))
                else: mkBlock(statSeq(stat(local = True)))

        open def moduleOpt(constr: DefDef, parents: List[Tree], stat: ListBuffer[Tree] => Unit): Template =
            """ Module       ::=  ':' INDENT {ModuleStat}_semi DEDENT
                EnumModule   ::=  ':' INDENT {EnemStat}_semi DEDENT
            """
            if tryAccept(COLON): indented(moduleBody(constr, parents, stat))
            else:
                checkNextNotIndented()
                Template(constr, parents, Nil, EmptyValDef, Nil)

        open def extendsAndModuleOpt(constr: DefDef, stat: ListBuffer[Tree] => Unit): Template =
            """ [Extends] [Module]  |  [Extends] [EnumModule]"""
            moduleOpt(constr, extendsClause(), stat)

        open def moduleBody(constr: DefDef, parents: List[Tree], stat: ListBuffer[Tree] => Unit): Template =
            """ ModuleBody    ::=  {ModuleStat}_semi"""
            Template(constr, parents, Nil, EmptyValDef, statSeq(stat))

        open def compilationUnit(): Tree =  # a PackageDef without statements would have no position
            """ CompilationUnit   ::=  ModuleBody"""
            if `in`.token == EOF: EmptyTree
            else: wrapInPackage(maybeWrapInModule(moduleBody(emptyConstructor, Nil, stat(local = False))))

        open def wrapInPackage(ts: List[Tree]): Tree =
            """spec
                Lookup the path of the `compilationUnit.source` file. Follow directories
                outwards as long as each directory has a `package.mc` file. The outermost
                such directory is the root of the project. Then generate a PackageDef definition
                corresponding to the path from the root to the directory where source is
                that wraps `ts`.
            """
            def isPackageDir(dir: io.Directory) = (dir / "package.mc").isFile

            def pkgPath(dir: io.Directory, acc: List[String]): List[String] =
                """ The names of the directories from below the project root down to `dir`"""
                parent = dir.parent
                if dir.jpath.getParent != None and isPackageDir(parent): pkgPath(parent, dir.name :: acc) else: acc

            pkgNames =
                jpath =
                    match source.file:
                    case None: None
                    case file: file.jpath

                if jpath == None: Nil
                else:
                    dir = io.Path(jpath).toAbsolute.parent
                    if isPackageDir(dir): pkgPath(dir, Nil) else: Nil

            def wrap(pkgNames: List[String]): PackageDef =
                match pkgNames:
                case Nil: PackageDef(Ident(nme.EMPTY_PACKAGE).withSpan(Span(0, 0)), ts)
                case name :: Nil: PackageDef(Ident(name.toTermName), ts)
                case name :: names: PackageDef(Ident(name.toTermName), wrap(names) :: Nil)

            wrap(pkgNames)
        end wrapInPackage

        open def maybeWrapInModule(modul: Template): List[Tree] =
            sourceName = ctx.compilationUnit.source.name.takeWhile(_ != c'.')

            def matchesFileName(stat: Tree) =
                match stat:
                case (ModuleDef(_, _) | TypeDef(_, _: Template)) as stat: stat.name.toString == sourceName
                case (_: Import): True
                case _: False

            match modul:
            case Template(_, Nil, EmptyValDef, _) as module if modul.body.forall(matchesFileName): modul.body
            case _: ModuleDef(sourceName.toTermName, modul).withAttachment(TopLevelWrapper, ()) :: Nil

        open def parse(): Tree =
            """ This is the general parse entry point."""
            t = compilationUnit()
            accept(EOF)
            t
