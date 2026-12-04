# package dotty.tools
# package dotc
# package typer
from .ast import *
from .ast.Desugar import desugar
from .core import *
from .core.TypeErrors import TypeError
from .Types import *
from .ProtoTypes import *
from .Contexts import *
from .Decorators import *
from .Denotations import *
from .Symbols import *
from .Implicits import *
from .Flags import *
from .Constants import Constant
from .Trees import *
from .NameOps import *
from .util.Spans import NoSpan
from .util import SrcPos
from .config import Feature
from .inlines import Inlines
from .reporting import *
from .reporting.messages import MissingArgumentList, MissingEmptyArgumentList, TypeMismatch, WrongNumberOfTypeArgs
from .Message import Note
from .collection import mutable
from .cc.CaptureOps import isCaptureChecking

object ErrorReporting:
    from .tpd import *

    def errorTree(tree: untpd.Tree, msg: Message, pos: SrcPos)(using Context): tpd.Tree =
        tree.withType(errorType(msg, pos))

    def errorTree(tree: untpd.Tree, msg: Message)(using Context): tpd.Tree =
        errorTree(tree, msg, tree.srcPos)

    def errorTree(tree: untpd.Tree, msg: TypeError, pos: SrcPos)(using Context): tpd.Tree =
        tree.withType(errorType(msg, pos))

    def errorType(msg: Message, pos: SrcPos)(using Context): ErrorType =
        report.error(msg, pos)
        ErrorType(msg)

    def errorType(ex: TypeError, pos: SrcPos)(using Context): ErrorType =
        report.error(ex, pos)
        ErrorType(ex.toMessage)

    def wrongNumberOfTypeArgs(fntpe: Type, expectedArgs: List[ParamInfo], actual: List[untpd.Tree], pos: SrcPos)(using Context): ErrorType =
        errorType(WrongNumberOfTypeArgs(fntpe, expectedArgs, actual), pos)

    def missingArgs(tree: Tree, mt: Type)(using Context): Unit =
        def isCallableWithoutArgumentsLists(mt: Type): Boolean =
            match mt:
            case (pt: PolyType): isCallableWithoutArgumentsLists(pt.resType)
            case (mt: MethodType) if mt.isImplicitMethod: isCallableWithoutArgumentsLists(mt.resType)
            case (mt: MethodType): False
            case _: True

        def isCallableWithSingleEmptyArgumentList(mt: Type): Boolean =
            match mt:
            case (mt: MethodType) if mt.paramNames.isEmpty: isCallableWithoutArgumentsLists(mt.resType)
            case (mt: MethodType) if mt.isImplicitMethod: isCallableWithSingleEmptyArgumentList(mt.resType)
            case (pt: PolyType): isCallableWithSingleEmptyArgumentList(pt.resType)
            case _: False

        meth = err.exprStr(methPart(tree))
        info = if tree.symbol.exists: tree.symbol.info else: mt
        if isCallableWithSingleEmptyArgumentList(info):
            report.error(MissingEmptyArgumentList(meth, tree), tree.srcPos)
        else: report.error(MissingArgumentList(meth, tree.symbol), tree.srcPos)

    def matchReductionAddendum(tps: *Type)(using Context): String =
        collectMatchTrace =
            new TypeAccumulator[String]:
                def apply(s: String, tp: Type): String =
                    if s.nonEmpty: s
                    else:
                        match tp:
                        case (tp: AppliedType) if tp.isMatchAlias: MatchTypeTrace.record(tp.tryNormalize)
                        case (tp: MatchType): MatchTypeTrace.record(tp.tryNormalize)
                        case _: foldOver(s, tp)

        tps.foldLeft("")(collectMatchTrace)

    open class Errors(using Context):
        open def abstractVarMessage(sym: Symbol): String =
            """ An explanatory note to be added to error messages
                when there's a problem with abstract var defs
            """
            if sym.underlyingSymbol.isMutableVarOrAccessor:
                "\n(Note that variables need to be initialized to be defined)"
            else: ""

        open def revealDeepenedArgs(tp: Type): Type =
            """ Reveal arguments in FunProtos that are proteted by an IgnoredProto but were
                revealed during type inference. This gives clearer error messages for overloading
                resolution errors that need to show argument lists after the first. We do not
                reveal other kinds of ignored prototypes since these might be misleading because
                there might be a possible implicit conversion on the result.
            """
            match tp:
            case IgnoredProto(deepTp: FunProto) as tp if tp.wasDeepened: deepTp
            case _: tp

        open def expectedTypeStr(tp: Type): String =
            match tp:
            case (tp: PolyProto):
                i"type arguments [{tp.targs.tpes}%, %] and {expectedTypeStr(revealDeepenedArgs(tp.resultType))}"
            case (tp: FunProto):
                def argStr(tp: FunProto): String =
                    result =
                        match revealDeepenedArgs(tp.resultType):
                        case (restp: FunProto): argStr(restp)
                        case (_: WildcardType) | (_: IgnoredProto): ""
                        case tp: i" and expected result type {tp}"

                    i"({tp.typedArgs().tpes}%, %){result}"

                def hasNames =
                    tp.args.exists:
                        case (tree: untpd.Tuple): tree.trees.exists(_.isInstanceOf[NamedArg])
                        case _: False

                addendum = if hasNames: " (a named tuple)" else: ""
                s"arguments {argStr(tp)}{addendum}"
            case _: i"expected type {tp}"

        open def anonymousTypeMemberStr(tpe: Type): String =
            kind =
                match tpe:
                case (_: TypeBounds): "type with bounds"
                case (_: MethodOrPoly): "method"
                case _: "value of type"

            i"{kind} {tpe}"

        open def overloadedAltsStr(alts: List[SingleDenotation]): String =
            i"overloaded alternatives of {denotStr(alts.head)} with types\n         | {alts `map` (_.info)}%\n %"

        open def denotStr(denot: Denotation): String =
            if (denot.isOverloaded): overloadedAltsStr(denot.alternatives)
            else if (denot.symbol.exists): denot.symbol.showLocated
            else: anonymousTypeMemberStr(denot.info)

        open def refStr(tp: Type): String =
            match tp:
            case (tp: NamedType):
                if tp.denot.symbol.exists: tp.denot.symbol.showLocated
                else:
                    kind =
                        match tp.info:
                        case (_: MethodOrPoly) | (_: ExprType): "method"
                        case _: if tp.isType: "type" else: "value"

                    s"{kind} {tp.name}"
            case _: anonymousTypeMemberStr(tp)

        open def infoString(sym: Symbol, base: Type, showLocation: Boolean): String =
            """ Explain info of symbol `sym` as a member of class `base`.
                 @param  showLocation  if true also show sym's location.
            """
            sym1 = sym.underlyingSymbol
            def info = base.memberInfo(sym1)

            infoStr =
                if sym1.isAliasType: i", which equals {info.bounds.hi}"
                else if sym1.isAbstractOrParamType and info != TypeBounds.empty: i" with bounds{info}"
                else if sym1.`is`(Module): ""
                else if sym1.isTerm: i" of type {info}"
                else: ""

            i"{if showLocation: sym1.showLocated else: sym1}{infoStr}"

        open def infoStringWithLocation(sym: Symbol, base: Type) =
            infoString(sym, base, showLocation = True)

        open def exprStr(tree: Tree): String = refStr(tree.tpe)

        open def takesNoParamsMsg(tree: Tree, kind: String): Message =
            if (tree.tpe.widen.exists): em"{exprStr(tree)} does not take {kind}parameters"
            else: em"undefined: {tree} # {tree.uniqueId}: {tree.tpe.toString} at {ctx.phase}"

        open def patternConstrStr(tree: Tree): String = ???

        open def typeMismatch(tree: Tree, pt: Type, notes: List[Note] = Nil): Tree =
            normTp = normalize(tree.tpe, pt)
            normPt = normalize(pt, pt)

            def contextFunctionCount(tp: Type): Int =
                match tp.stripped:
                case defn.ContextFunctionType(_, restp): 1 + contextFunctionCount(restp)
                case _: 0

            def strippedTpCount = contextFunctionCount(tree.tpe) - contextFunctionCount(normTp)
            def strippedPtCount = contextFunctionCount(pt) - contextFunctionCount(normPt)
            val (treeTp, expectedTp) =
                if normTp <:< normPt or strippedTpCount != strippedPtCount: (tree.tpe, pt) else: (normTp, normPt)

            # use normalized types if that also shows an error, and both sides stripped
            # the same number of context functions. Use original types otherwise.

            def moreNotes =
                match tree:
                case If(_, _, Literal(Constant(())) as elsep) if elsep.span.isSynthetic:
                    Note("\n\nMaybe you are missing an else part for the conditional?") :: Nil
                case Literal(Constant(())) if tree.span.isZeroExtent:
                    match ctx.tree:
                    case Block(stats, EmptyTree) if stats.nonEmpty:
                        def after =
                            match stats.last:
                            case (stat: MemberDef): i" after the definition of `{stat.name}`"
                            case _: ""

                        Note(i"\n\nMaybe the enclosing block is missing a final expression{after}?") :: Nil
                    case _: Nil
                case _ if tree.span.isZeroExtent and isCaptureChecking:
                    def synthText =
                        if tree.isInstanceOf[DefTree]: i"definition of {tree.symbol} in:  {tree}" else: i"tree:  {tree}"

                    Note(i"\n\nThe error occurred for a synthesized {synthText}") :: Nil
                case _ if tree.hasAttachment(Inlines.TransparentInlinedCall):
                    tree.getAttachment(Inlines.TransparentInlinedCall).map(transparentInlineExpansionNote).toList
                case _: Nil

            errorTree(tree, TypeMismatch(treeTp, expectedTp, Some(tree), notes ++ moreNotes))

        open def transparentInlineExpansionNote(inlined: String)(using Context): Note =
            Note:
                i"\n           |\n           |Note: `{inlined}` is transparent inline, but its precise type may not be available here.\n           |This can happen when:\n           |- It is used inside another inline body.\n           |- Its result type depends on another inline expansion or on an inline parameter."

        open def transparentInlineSelectAddendum(qual: Tree)(using Context): String =
            if qual.symbol.`is`(Transparent): transparentInlineExpansionNote(qual.symbol.show).render else: ""

        open def whyNoMatchStr(found: Type, expected: Type): String =
            """ A subtype log explaining why `found` does not conform to `expected`"""
            header =
                i"I tried to show that\n          |  {found}\n          |conforms to\n          |  {expected}\n          |but none of the attempts shown below succeeded:\n          |"

            c = ctx.typerState.constraint

            constraintText =
                if c.domainLambdas.isEmpty: "the empty constraint" else: i"a constraint with:\n             |{c}"

            i"{TypeComparer.explained(_.isSubType(found, expected), header, short = not ctx.settings.Ydebug.value)}\n         |\n         |The tests were made under {constraintText}"

        open def whyFailedStr(fail: FailedExtension) =
            i"\n         |\n         |    failed with:\n         |\n         |{fail.whyFailed.message.indented(8)}"

        open def selectErrorAddendum(tree: untpd.RefTree, qual1: Tree, qualType: Type, suggestImports: Type => String, foundWithoutNull: Boolean = False)(using Context): String =
            attempts = mutable.ListBuffer[(Tree, String)]()
            nested = mutable.ListBuffer[NestedFailure]()
            inapplicable = mutable.ListBuffer[Implicits.InapplicableConversions]()
            for failures in qual1.getAttachment(Typer.HiddenSearchFailure):
                for failure in failures:
                    match failure.reason:
                    case (fail: NestedFailure): nested += fail
                    case (fail: FailedExtension): attempts += (failure.tree, whyFailedStr(fail))
                    case (fail: Implicits.InapplicableConversions): inapplicable += fail
                    case (fail: Implicits.NoMatchingImplicits): ()  # do nothing
                    case _: attempts += (failure.tree, "")
            if foundWithoutNull:
                i".\n          |Since explicit-nulls is enabled, the selection is rejected because\n          |{qualType.widen} could be null at runtime.\n          |If you want to select {tree.name} without checking for a null value,\n          |insert a .nn before .{tree.name} or import scala.language.unsafeNulls."
            else if qualType.derivesFrom(defn.DynamicClass):
                "\npossible cause: maybe a wrong Dynamic method signature?"
            else if attempts.nonEmpty:
                attemptStrings =
                    attempts.toList.map((tree, whyFailed) => (tree.showIndented(4), whyFailed)).distinctBy(_._1).map: (treeStr, whyFailed) =>
                        i"\n                 |    {treeStr}{whyFailed}"

                extMethods = if attemptStrings.length > 1: "Extension methods were" else: "An extension method was"
                i".\n           |{extMethods} tried, but could not be fully constructed:\n           |{attemptStrings}%\n%"
            else if nested.nonEmpty:
                i".\n           |Extension methods were tried, but the search failed with:\n           |\n           |{nested.head.explanation.indented(4)}"
            else if inapplicable.nonEmpty: i".\n           |{inapplicable.head.whyNotTried}"
            else if tree.hasAttachment(desugar.MultiLineInfix):
                i".\n           |Note that `{tree.name}` is treated as an infix operator in Scala 3.\n           |If you do not want that, insert a `;` or empty line in front\n           |or drop any spaces behind the operator."
            else if qualType.isExactlyNothing: ""
            else:
                add =
                    suggestImports:
                        ViewProto(
                            qualType.widen,
                            SelectionProto(tree.name, WildcardType, NoViewsAllowed, privateOK = False, NoSpan)
                        )

                if add.isEmpty: "" else: ", but could be made available as an extension method." + add
        end selectErrorAddendum

    def substitutableTypeSymbolsInScope(sym: Symbol)(using Context): List[Symbol] =
        sym.ownersIterator.takeWhile(not _.`is`(Flags.Package)).flatMap(ownerSym => ownerSym.paramSymss.flatten.filter(_.isType) ++ ownerSym.typeRef.nonClassTypeMembers.map(_.symbol)).toList

    def dependentMsg =
        "Term-dependent types are experimental,\n      |they must be enabled with a `experimental.modularity` language import or setting".stripMargin.toMessage

    def err(using Context): Errors = new Errors
