# package dotty.tools
# package dotc
# package reporting
from .core import *
from .core.TypeErrors import CyclicReference, MissingType
from .Contexts import *
from .Decorators import *
from .Symbols import *
from .Names import *
from .NameOps import *
from .Types import Type, *
from .Flags import *
from .Phases import *
from .Denotations import SingleDenotation
from .SymDenotations import SymDenotation
from .NameKinds import ContextFunctionParamName, WildcardParamName, SimpleNameKind
from .parsing.Scanners import Token
from .parsing import Tokens
from .Tokens import showToken
from .printing.Highlighting import *
from .printing import Formatting
from .ErrorMessageID import *
from .ast.Trees import *
from .ast.Desugar import desugar
from .ast import tpd
from .ast import untpd
from .config import Feature, MigrationVersion, ScalaVersion
from .transform.patmat import Space
from .transform.patmat import SpaceEngine
from .typer.ErrorReporting import err, matchReductionAddendum, substitutableTypeSymbolsInScope
from .typer.ProtoTypes import FunProto, ViewProto, ApplyingProto
from .typer.Implicits import *
from .typer import Inferencing
from .StdNames import nme
from .Formatting import delay, hl
from scala.util.matching import Regex
from java.util.regex.Matcher import quoteReplacement
from .cc import CaptureSet
from .cc.Capability.Capabilities import Capability
from .dotty.tools.dotc.rewrites.Rewrites import ActionPatch
from .dotty.tools.dotc.util.Spans import Span
from .dotty.tools.dotc.util import SourcePosition
from .dotty.tools.dotc.util import SourceFile
from .dotty.tools.dotc.config import SourceVersion
from .DidYouMean import *
from .Message import Disambiguation, Note

abstract class SyntaxMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    """  Messages
        ========
        The role of messages is to provide the necessary details for a simple to
        understand diagnostic event. Each message can be turned into a message
        container (one of the above) by calling the appropriate method on them.
        For instance:

        ```scala
        EmptyCatchBlock(tree).error(pos)   // res: Error
        EmptyCatchBlock(tree).warning(pos) // res: Warning
        ```
    """
    open def kind = MessageKind.Syntax

abstract class TypeMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    open def kind = MessageKind.Type

trait ShowMatchTrace(tps: *Type)(using Context) extends Message:
    override open def msgPostscript(using Context): String =
        super.msgPostscript + matchReductionAddendum(*tps)

abstract class TypeMismatchMsg(found: Type, open val expected: Type)(errorId: ErrorMessageID)(using Context) extends Message(errorId), ShowMatchTrace(found, expected):
    open def kind = MessageKind.TypeMismatch
    open def explain(using Context) = err.whyNoMatchStr(found, expected)
    override open def canExplain = True

abstract class NamingMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId), NoDisambiguation:
    open def kind = MessageKind.Naming

abstract class DeclarationMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    open def kind = MessageKind.Declaration

abstract class NotFoundMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    """ A simple not found message (either for idents, or member selection.
        Messages of this class are sometimes dropped in favor of other, more
        specific messages.
    """
    open def kind = MessageKind.NotFound
    def name: Name

abstract class PatternMatchMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    open def kind = MessageKind.PatternMatch

abstract class CyclicMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    open def kind = MessageKind.Cyclic
    val ex: CyclicReference
    #[protected]# open def cycleSym = ex.denot.symbol

    #[protected]# open def debugInfo =
        if ctx.settings.YdebugCyclic.value:
            "\n\nStacktrace:" + ex.getStackTrace().mkString("\n    ", "\n    ", "")
        else: "\n\n Run with both -explain-cyclic and -Ydebug-cyclic to see full stack trace."

    #[protected]# open def context: String =
        trace = ex.optTrace
        if trace != None:  # map with identity will turn Context ?=> String elements to String elements
            s"\n\nThe error occurred while trying to {trace.map(identity).mkString("\n  which required to ")}{debugInfo}"
        else: "\n\n Run with -explain-cyclic for more details."
end CyclicMsg

abstract class ReferenceMsg(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    open def kind = MessageKind.Reference

abstract class StagingMessage(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    override def kind = MessageKind.Staging

abstract class CapturesMessage(errorId: ErrorMessageID)(using Context) extends Message(errorId):
    override def kind = MessageKind.CaptureChecking

abstract class EmptyCatchOrFinallyBlock(tryBody: untpd.Tree, errNo: ErrorMessageID)(using Context) extends SyntaxMsg(errNo):
    open def explain(using Context) =
        tryString =
            match tryBody:
            case Block(Nil, untpd.EmptyTree): "{}"
            case _: tryBody.show

        code1 =
            s"|import scala.util.control.NonFatal\n          |\n          |try {tryString} catch {{\n          |  case NonFatal(e) => ???\n          |}}".stripMargin

        code2 =
            s"|try {tryString} finally {{\n          |  // perform your cleanup here!\n          |}}".stripMargin

        i"|A {hl("try")} expression should be followed by some mechanism to handle any exceptions\n        |thrown. Typically a {hl("catch")} expression follows the {hl("try")} and pattern matches\n        |on any expected exceptions. For example:\n        |\n        |{code1}\n        |\n        |It is also possible to follow a {hl("try")} immediately by a {hl("finally")} - letting the\n        |exception propagate - but still allowing for some clean up in {hl("finally")}:\n        |\n        |{code2}\n        |\n        |It is recommended to use the {hl("NonFatal")} extractor to catch all exceptions as it\n        |correctly handles transfer functions like {hl("return")}."

open class EmptyCatchBlock(tryBody: untpd.Tree)(using Context) extends EmptyCatchOrFinallyBlock(tryBody, EmptyCatchBlockID):
    open def msg(using Context) =
        i"|The {hl("catch")} block does not contain a valid expression, try\n        |adding a case like - {hl("case e: Exception =>")} to the block"

open class EmptyCatchAndFinallyBlock(tryBody: untpd.Tree)(using Context) extends EmptyCatchOrFinallyBlock(tryBody, EmptyCatchAndFinallyBlockID):
    open def msg(using Context) =
        i"|A {hl("try")} without {hl("catch")} or {hl("finally")} is equivalent to putting\n        |its body in a block; no exceptions are handled."

open class DeprecatedWithOperator(rewrite: String)(using Context) extends SyntaxMsg(DeprecatedWithOperatorID):
    open def msg(using Context) =
        i"{hl("with")} as a type operator has been deprecated; use {hl("&")} instead{rewrite}"

    open def explain(using Context) =
        i"|Dotty introduces intersection types - {hl("&")} types. These replace the\n        |use of the {hl("with")} keyword. There are a few differences in\n        |semantics between intersection types and using {hl("with")}."

open class CaseClassMissingParamList(cdef: untpd.TypeDef)(using Context) extends SyntaxMsg(CaseClassMissingParamListID):
    open def msg(using Context) = i"|A {hl("case class")} must have at least one parameter list"

    open def explain(using Context) =
        i"|{cdef.name} must have at least one parameter list, if you would rather\n        |have a singleton representation of {cdef.name}, use a \"{hl("case object")}\".\n        |Or, add an explicit {hl("()")} as a parameter list to {cdef.name}."

open class AnonymousFunctionMissingParamType(param: untpd.ValDef, tree: untpd.Function, inferredType: Type, expectedType: Type)(using Context) extends TypeMsg(AnonymousFunctionMissingParamTypeID):
    open def msg(using Context) =
        paramDescription =
            if param.name.`is`(WildcardParamName) or param.name.`is`(ContextFunctionParamName) or MethodType.syntheticParamNames(tree.args.length + 1).contains(param.name):
                i"\nin expanded function:\n  {tree}"
            else: ""

        inferred = if inferredType == WildcardType: "" else: i"\nWhat I could infer was: {inferredType}"

        expected =
            if expectedType == WildcardType: ""
            else: i"\nExpected type for the whole anonymous function:\n  {expectedType}"

        i"Missing parameter type\n       |\n       |I could not infer the type of the parameter {param.name}{paramDescription}{inferred}{expected}"

    open def explain(using Context) = ""

open class WildcardOnTypeArgumentNotAllowedOnNew()(using Context) extends SyntaxMsg(WildcardOnTypeArgumentNotAllowedOnNewID):
    open def msg(using Context) = "Type argument must be fully defined"

    open def explain(using Context) =
        val code1: String =
            "\n        |object TyperDemo {\n        |  class Team[A]\n        |  val team = new Team[?]\n        |}\n      ".stripMargin

        val code2: String =
            "\n        |object TyperDemo {\n        |  class Team[A]\n        |  val team = new Team[Int]\n        |}\n      ".stripMargin

        i"|Wildcard on arguments is not allowed when declaring a new type.\n        |\n        |Given the following example:\n        |\n        |{code1}\n        |\n        |You must complete all the type parameters, for instance:\n        |\n        |{code2} "

# Type Errors ------------------------------------------------------------ //
open class DuplicateBind(bind: untpd.Bind, tree: untpd.CaseDef)(using Context) extends NamingMsg(DuplicateBindID):
    open def msg(using Context) = i"duplicate pattern variable: {bind.name}"

    open def explain(using Context) =
        pat = tree.pat.show

        guard =
            match tree.guard:
            case untpd.EmptyTree: ""
            case guard: s"if {guard.show}"

        body =
            match tree.body:
            case Block(Nil, untpd.EmptyTree): ""
            case body: s" {body.show}"

        caseDef = s"case {pat}{guard} => {body}"
        i"|For each {hl("case")} bound variable names have to be unique. In:\n        |\n        |{caseDef}\n        |\n        |{bind.name} is not unique. Rename one of the bound variables!"

open class MissingIdent(tree: untpd.Ident, treeKind: String, open val name: Name, proto: Type)(using Context) extends NotFoundMsg(MissingIdentID):
    open def msg(using Context) =
        missing = name.show

        # If we're looking for a term or type X and a type or term X respectively is in scope, don't emit "Not found: X" as that's confusing for beginners
        wrongKind =
            inScopeCandidates(not name.isTypeName, isApplied = proto.isInstanceOf[FunProto], rootImportOK = True).closestTo(
                missing,
                maxDist = 0
            )

        if wrongKind.nonEmpty:
            if name.isTypeName:
                extra = if wrongKind.exists(_._2.sym.denot.`is`(Module)): f" - did you mean {name}.type?" else: ""
                i"Expected a type, but found a term: {name}{extra}"
            else:
                match wrongKind.find(_._2.sym.isClass):
                case Some((_, binding)):
                    cls = binding.sym
                    match proto:
                    case (_: ApplyingProto) if cls.isOneOf(AbstractOrTrait):
                        i"{cls} is abstract, cannot be instantiated"
                    case _: i"{cls} does not have a companion object"
                case _: i"Expected a term, but found a type: {name}"
        else:
            candidates =
                inScopeCandidates(name.isTypeName, isApplied = proto.isInstanceOf[FunProto], rootImportOK = True).closestTo:
                    missing

            addendum = didYouMean(candidates, proto, "")
            i"Not found: {treeKind}{name}{addendum}"

    open def explain(using Context) =
        i"|Each identifier in Scala needs a matching declaration. There are two kinds of\n        |identifiers: type identifiers and value identifiers. Value identifiers are introduced\n        |by `val`, `def`, or `object` declarations. Type identifiers are introduced by `type`,\n        |`class`, `enum`, or `trait` declarations.\n        |\n        |Identifiers refer to matching declarations in their environment, or they can be\n        |imported from elsewhere.\n        |\n        |Possible reasons why no matching declaration was found:\n        | - The declaration or the use is misspelled.\n        | - An import is missing.\n        | - The declaration exists but refers to a type in a context where a term is expected, or vice-versa."

open class TypeMismatch(open val found: Type, expected: Type, open val inTree: Option[untpd.Tree], open val notes: List[Note] = Nil)(using Context) extends TypeMismatchMsg(found, expected)(TypeMismatchID):
    private val shouldSuggestNN =
        if ctx.mode.`is`(Mode.SafeNulls) and expected.isValueType: found `frozen_<:<` OrNull(expected)
        else: False

    open def msg(using Context) =
        # replace constrained TypeParamRefs and their typevars by their bounds where possible
        # and the bounds are not f-bounds.
        # The idea is that if the bounds are also not-subtypes of each other to report
        # the type mismatch on the bounds instead of the original TypeParamRefs, since
        # these are usually easier to analyze. We exclude F-bounds since these would
        # lead to a recursive infinite expansion.
        object reported extends TypeMap, CaptureSet.IdentityCaptRefMap:
            var notes: String := ""
            def setVariance(v: Int) = variance := v
            val constraint = mapCtx.typerState.constraint
            var fbounded := False

            def apply(tp: Type): Type =
                ctx.handleRecursive("report type mismatch for", tp):
                    match tp:
                    case (tp: TypeParamRef):
                        match constraint.entry(tp):
                        case (bounds: TypeBounds):
                            if variance < 0: apply(TypeComparer.fullUpperBound(tp))
                            else if variance > 0: apply(TypeComparer.fullLowerBound(tp))
                            else: tp
                        case NoType: tp
                        case instType: apply(instType)
                    case (tp: TypeVar): apply(tp.stripTypeVar)
                    case (tp: LazyRef):
                        fbounded := True
                        tp
                    case TypeRef(pre, _) as tp:
                        if pre != NoPrefix and not pre.member(tp.name).exists:
                            notes += i"\n                   |\n                   |Note that I could not resolve reference {tp}.\n                   |{MissingType(pre, tp.name).reason}"
                        mapOver(tp)
                    case _: mapOver(tp)

        preface = notes.filter(_.showAsPrefix).map(_.render).mkString
        found1 = reported(found)
        reported.setVariance(-1)
        expected1 = reported(expected)
        val (found2, expected2) =
            if (found1 `frozen_<:<` expected1) or reported.fbounded: (found, expected) else: (found1, expected1)
        val (foundStr, expectedStr) = Formatting.typeDiff(found2.normalized, expected2.normalized)

        extra =
            if defn.isFunctionNType(found) and SAMType.deconstruct(expected, ignoreFinalOrSealed = False).isEmpty and SAMType.deconstruct(expected, ignoreFinalOrSealed = True).nonEmpty:
                i"\nNote that conversion from a function to a single abstract method type is only possible if the type is neither {hl("final")} nor {hl("sealed")}"
            else: ""

        i"|{preface}Found:    {foundStr}\n        |Required: {expectedStr}{reported.notes}{extra}"
    end msg

    override open def msgPostscript(using Context): String =
        def importSuggestions =
            if expected.isTopType or found.isBottomType: ""
            else: ctx.typer.importSuggestionAddendum(ViewProto(found.widen, expected))

        notes.filter(not _.showAsPrefix).map(_.render).mkString + super.msgPostscript + importSuggestions

    override open def explain(using Context) =
        treeStr = inTree.map(x => s"\nTree:\n\n{x.show}\n").getOrElse("")
        treeStr + "\n" + super.explain

    override open def actions(using Context) =
        match inTree:
        case Some(tree) if shouldSuggestNN:
            content = tree.source.textContent().substring(tree.srcPos.startPos.start, tree.srcPos.endPos.end)

            replacement =
                match tree:
                case Apply(_, _) as a if not a.hasAttachment(desugar.WasTypedInfix): content + ".nn"
                case (Select(_, _) | Ident(_)): content + ".nn"
                case _: "(" + content + ").nn"

            List:
                CodeAction(
                    title = "Add .nn",
                    description = `None`,
                    patches = List(ActionPatch(tree.srcPos.sourcePos, replacement))
                )
        case _: List()

open class NotAMember(site: Type, open val name: Name, selected: String, proto: Type, addendum: => String = "")(using Context) extends NotFoundMsg(NotAMemberID), ShowMatchTrace(site):
    #println(i"site = $site, decls = ${site.decls}, source = ${site.typeSymbol.sourceFile}") //DEBUG

    open def msg(using Context) =
        missing = name.show

        enumClause =
            if ((name `eq` nme.values) or (name `eq` nme.valueOf)) and site.classSymbol.companionClass.isEnumClass:
                kind = if name `eq` nme.values: i"{nme.values} array" else: i"{nme.valueOf} lookup method"
                # an assumption is made here that the values and valueOf methods were not generated
                # because the enum defines non-singleton cases
                i"\n            |Although {site.classSymbol.companionClass} is an enum, it has non-singleton cases,\n            |meaning a {kind} is not defined"
            else: ""

        def prefixEnumClause(addendum: String) =
            if enumClause.nonEmpty: s".{enumClause}{addendum}" else: addendum

        finalAddendum =
            if addendum.nonEmpty: prefixEnumClause(addendum)
            else:
                hint =
                    didYouMean(
                        memberCandidates(site, name.isTypeName, isApplied = proto.isInstanceOf[FunProto]).closestTo(missing).map((d, sym) => (d, Binding(sym.name, sym, site))),
                        proto,
                        prefix = match site:
                            case (site: NamedType): i"{site.name}."
                            case site: i"{site}."
                    )

                if hint.isEmpty: prefixEnumClause("") else: hint + enumClause

        i"{selected} {name} is not a member of {site.widen}{finalAddendum}"

    open def explain(using Context) = ""

open class EarlyDefinitionsNotSupported()(using Context) extends SyntaxMsg(EarlyDefinitionsNotSupportedID):
    open def msg(using Context) = "Early definitions are not supported; use trait parameters instead"

    open def explain(using Context) =
        code1 =
            "|trait Logging {\n          |  val f: File\n          |  f.open()\n          |  onExit(f.close())\n          |  def log(msg: String) = f.write(msg)\n          |}\n          |\n          |class B extends Logging {\n          |  val f = new File(\"log.data\") // triggers a NullPointerException\n          |}\n          |\n          |// early definition gets around the NullPointerException\n          |class C extends {\n          |  val f = new File(\"log.data\")\n          |} with Logging".stripMargin

        code2 =
            "|trait Logging(f: File) {\n          |  f.open()\n          |  onExit(f.close())\n          |  def log(msg: String) = f.write(msg)\n          |}\n          |\n          |class C extends Logging(new File(\"log.data\"))".stripMargin

        i"|Earlier versions of Scala did not support trait parameters and \"early\n        |definitions\" (also known as \"early initializers\") were used as an alternative.\n        |\n        |Example of old syntax:\n        |\n        |{code1}\n        |\n        |The above code can now be written as:\n        |\n        |{code2}\n        |"

open class TopLevelImplicitClass(cdef: untpd.TypeDef)(using Context) extends SyntaxMsg(TopLevelImplicitClassID):
    open def msg(using Context) = i"An {hl("implicit class")} may not be top-level"

    open def explain(using Context) =
        val TypeDef(name, Template(constr0, parents, _self_, _) as impl) = (cdef: @unchecked)

        exampleArgs =
            if (constr0.termParamss.isEmpty): "..."
            else: constr0.termParamss(0).map(_.withMods(untpd.Modifiers()).show).mkString(", ")

        def defHasBody[T] = impl.body.exists(not _.isEmpty)
        exampleBody = if (defHasBody): "{\n ...\n }" else: ""
        i"|There may not be any method, member or object in scope with the same name as\n        |the implicit class and a case class automatically gets a companion object with\n        |the same name created by the compiler which would cause a naming conflict if it\n        |were allowed.\n        |           |\n        |To resolve the conflict declare {cdef.name} inside of an {hl("object")} then import the class\n        |from the object at the use site if needed, for example:\n        |\n        |object Implicits {{\n        |  implicit class {cdef.name}({exampleArgs}){exampleBody}\n        |}}\n        |\n        |// At the use site:\n        |import Implicits.{cdef.name}"

open class ImplicitCaseClass(cdef: untpd.TypeDef)(using Context) extends SyntaxMsg(ImplicitCaseClassID):
    open def msg(using Context) = i"A {hl("case class")} may not be defined as {hl("implicit")}"

    open def explain(using Context) =
        i"|Implicit classes may not be case classes. Instead use a plain class:\n        |\n        |implicit class {cdef.name}...\n        |\n        |"

open class ImplicitClassPrimaryConstructorArity()(using Context) extends SyntaxMsg(ImplicitClassPrimaryConstructorArityID):
    open def msg(using Context) =
        "Implicit classes must accept exactly one primary constructor parameter"

    open def explain(using Context) =
        example = "implicit class RichDate(date: java.util.Date)"
        i"Implicit classes may only take one non-implicit argument in their constructor. For example:\n        |\n        | {example}\n        |\n        |While it’s possible to create an implicit class with more than one non-implicit argument,\n        |such classes aren’t used during implicit lookup.\n        |"

open class ObjectMayNotHaveSelfType(mdef: untpd.ModuleDef)(using Context) extends SyntaxMsg(ObjectMayNotHaveSelfTypeID):
    open def msg(using Context) = i"{hl("object")}s must not have a self {hl("type")}"

    open def explain(using Context) =
        val untpd.ModuleDef(name, tmpl) = mdef
        val ValDef(_, selfTpt, _) = tmpl._self_
        i"|{hl("object")}s must not have a self {hl("type")}:\n        |\n        |Consider these alternative solutions:\n        |  - Create a trait or a class instead of an object\n        |  - Let the object extend a trait containing the self type:\n        |\n        |    object {name} extends {selfTpt.show}"

open class RepeatedModifier(modifier: String, source: SourceFile, span: Span)(using ctx: Context) extends SyntaxMsg(RepeatedModifierID):
    open def msg(using Context) = i"Repeated modifier {modifier}"

    open def explain(using Context) =
        code1 = "private private val Origin = Point(0, 0)"
        code2 = "private final val Origin = Point(0, 0)"
        i"This happens when you accidentally specify the same modifier twice.\n        |\n        |Example:\n        |\n        |{code1}\n        |\n        |instead of\n        |\n        |{code2}\n        |\n        |"

    override open def actions(using Context) =
        List:
            CodeAction(
                title = s"Remove repeated modifier: \"{modifier}\"",
                description = `None`,
                patches = List(ActionPatch(SourcePosition(source, span), ""))
            )

open class InterpolatedStringError()(using ctx: Context) extends SyntaxMsg(InterpolatedStringErrorID):
    open def msg(using Context) = "Error in interpolated string: identifier or block expected"

    open def explain(using Context) =
        code1 = "s\"$new Point(0, 0)\""
        code2 = "s\"${new Point(0, 0)}\""
        i"|This usually happens when you forget to place your expressions inside curly braces.\n        |\n        |{code1}\n        |\n        |should be written as\n        |\n        |{code2}\n        |"

open class UnboundPlaceholderParameter()(using ctx: Context) extends SyntaxMsg(UnboundPlaceholderParameterID):
    open def msg(using Context) = i"Unbound placeholder parameter; incorrect use of {hl("_")}"

    open def explain(using Context) =
        i"|The {hl("_")} placeholder syntax was used where it could not be bound.\n        |Consider explicitly writing the variable binding.\n        |\n        |This can be done by replacing {hl("_")} with a variable (eg. {hl("x")})\n        |and adding {hl("x =>")} where applicable.\n        |\n        |Example before:\n        |\n        |{hl("{ _ }")}\n        |\n        |Example after:\n        |\n        |{hl("x => { x }")}\n        |\n        |Another common occurrence for this error is defining a val with {hl("_")}:\n        |\n        |{hl("val a = _")}\n        |\n        |But this val definition isn't very useful, it can never be assigned\n        |another value. And thus will always remain uninitialized.\n        |Consider replacing the {hl("val")} with {hl("var")}:\n        |\n        |{hl("var a = _")}\n        |\n        |Note that this use of {hl("_")} is not placeholder syntax,\n        |but an uninitialized var definition.\n        |Only fields can be left uninitialized in this manner; local variables\n        |must be initialized.\n        |\n        |Another occurrence for this error is self type definition.\n        |The {hl("_")} can be replaced with {hl("this")}.\n        |\n        |Example before:\n        |\n        |{hl("trait A { _: B => ... ")}\n        |\n        |Example after:\n        |\n        |{hl("trait A { this: B => ... ")}\n        |"

open class BadErased()(using ctx: Context) extends SyntaxMsg(BadErasedID):
    open def msg(using Context) = i"{hl("erased")} cannot be used here"

    open def explain(using Context) =
        i"|{hl("erased")} can be used only as a modifier in definitions or function parameters."

open class IllegalStartSimpleExpr(illegalToken: String)(using Context) extends SyntaxMsg(IllegalStartSimpleExprID):
    open def msg(using Context) = i"expression expected but {Red(illegalToken)} found"
    open def explain(using Context) = i"|An expression cannot start with {Red(illegalToken)}."

open class MissingReturnType()(using ctx: Context) extends SyntaxMsg(MissingReturnTypeID):
    open def msg(using Context) = "Missing return type"

    open def explain(using Context) =
        i"|An abstract declaration must have a return type. For example:\n        |\n        |trait Shape:\n        |  {hl("def area: Double")} // abstract declaration returning a Double"

open class MissingReturnTypeWithReturnStatement(method: Symbol)(using Context) extends SyntaxMsg(MissingReturnTypeWithReturnStatementID):
    open def msg(using Context) = i"{method} has a return statement; it needs a result type"

    open def explain(using Context) =
        i"|If a method contains a {hl("return")} statement, it must have an\n        |explicit return type. For example:\n        |\n        |{hl("def good: Int /* explicit return type */ = return 1")}"

open class YieldOrDoExpectedInForComprehension()(using Context) extends SyntaxMsg(YieldOrDoExpectedInForComprehensionID):
    open def msg(using Context) = i"{hl("yield")} or {hl("do")} expected"

    open def explain(using Context) =
        i"|When the enumerators in a for comprehension are not placed in parentheses or\n        |braces, a {hl("do")} or {hl("yield")} statement is required after the enumerators\n        |section of the comprehension.\n        |\n        |You can save some keystrokes by omitting the parentheses and writing\n        |\n        |{hl("val numbers = for i <- 1 to 3 yield i")}\n        |\n        |  instead of\n        |\n        |{hl("val numbers = for (i <- 1 to 3) yield i")}\n        |\n        |but the {hl("yield")} keyword is still required.\n        |\n        |For comprehensions that simply perform a side effect without yielding anything\n        |can also be written without parentheses but a {hl("do")} keyword has to be\n        |included. For example,\n        |\n        |{hl("for (i <- 1 to 3) println(i)")}\n        |\n        |can be written as\n        |\n        |{hl("for i <- 1 to 3 do println(i) // notice the 'do' keyword")}\n        |\n        |"

open class ProperDefinitionNotFound()(using Context) extends Message(ProperDefinitionNotFoundID):
    open def kind = MessageKind.DocComment
    open def msg(using Context) = i"Proper definition was not found in {hl("@usecase")}"

    open def explain(using Context) =
        noUsecase = "def map[B, That](f: A => B)(implicit bf: CanBuildFrom[List[A], B, That]): That"

        usecase =
            "|/** Map from List[A] => List[B]\n          |  *\n          |  * @usecase def map[B](f: A => B): List[B]\n          |  */\n          |def map[B, That](f: A => B)(implicit bf: CanBuildFrom[List[A], B, That]): That\n          |".stripMargin

        i"|Usecases are only supported for {hl("def")}s. They exist because with Scala's\n        |advanced type-system, we sometimes end up with seemingly scary signatures.\n        |The usage of these methods, however, needs not be - for instance the {hl("map")}\n        |function\n        |\n        |{hl("List(1, 2, 3).map(2 * _) // res: List(2, 4, 6)")}\n        |\n        |is easy to understand and use - but has a rather bulky signature:\n        |\n        |{noUsecase}\n        |\n        |to mitigate this and ease the usage of such functions we have the {hl("@usecase")}\n        |annotation for docstrings. Which can be used like this:\n        |\n        |{usecase}\n        |\n        |When creating the docs, the signature of the method is substituted by the\n        |usecase and the compiler makes sure that it is valid. Because of this, you're\n        |only allowed to use {hl("def")}s when defining usecases."

open class ByNameParameterNotSupported(tpe: untpd.Tree)(using Context) extends SyntaxMsg(ByNameParameterNotSupportedID):
    open def msg(using Context) =
        tpeStr =
            match tpe:
            case untpd.ByNameTypeTree(untpd.CapturesAndResult(_, tpe1)): i"=> {tpe1}"  # suppress CapturesAndResult encoding under cc
            case _: i"{tpe}"

        i"By-name parameter type {tpeStr} not allowed here."

    open def explain(using Context) =
        i"|By-name parameters act like functions that are only evaluated when referenced,\n        |allowing for lazy evaluation of a parameter.\n        |\n        |An example of using a by-name parameter would look like:\n        |{hl("def func(f: => Boolean) = f // 'f' is evaluated when referenced within the function")}\n        |\n        |An example of the syntax of passing an actual function as a parameter:\n        |{hl("def func(f: (Boolean => Boolean)) = f(true)")}\n        |\n        |or:\n        |\n        |{hl("def func(f: Boolean => Boolean) = f(true)")}\n        |\n        |And the usage could be as such:\n        |{hl("func(bool => // do something...)")}\n        |"

open class WrongNumberOfTypeArgs(fntpe: Type, expectedArgs: List[ParamInfo], actual: List[untpd.Tree])(using Context) extends SyntaxMsg(WrongNumberOfTypeArgsID):
    private val expectedCount = expectedArgs.length
    private val actualCount = actual.length
    private val msgPrefix = if (actualCount > expectedCount): "Too many" else: "Not enough"

    open def msg(using Context) =
        expectedArgString = expectedArgs.map(_.paramName.unexpandedName.show).mkString("[", ", ", "]")
        actualArgString = actual.map(_.show).mkString("[", ", ", "]")

        prettyName =
            try:
                match fntpe.termSymbol:
                case NoSymbol: fntpe.show
                case symbol: symbol.showFullName
            except Exception as ex: fntpe.show

        i"|{msgPrefix} type arguments for {prettyName}{expectedArgString}\n        |expected: {expectedArgString}\n        |actual:   {actualArgString}"

    open def explain(using Context) =
        tooManyTypeParams =
            "|val tuple2: (Int, String) = (1, \"one\")\n          |val list: List[(Int, String)] = List(tuple2)".stripMargin

        if (actualCount > expectedCount):
            i"|You have supplied too many type parameters\n          |\n          |For example List takes a single type parameter (List[A])\n          |If you need to hold more types in a list then you need to combine them\n          |into another data type that can contain the number of types you need,\n          |In this example one solution would be to use a Tuple:\n          |\n          |{tooManyTypeParams}"
        else:
            i"|You have not supplied enough type parameters\n          |If you specify one type parameter then you need to specify every type parameter."

open class IllegalVariableInPatternAlternative(name: Name)(using Context) extends SyntaxMsg(IllegalVariableInPatternAlternativeID):
    open def msg(using Context) = i"Illegal variable {name} in pattern alternative"

    open def explain(using Context) =
        varInAlternative =
            "|def g(pair: (Int,Int)): Int = pair match {\n          |  case (1, n) | (n, 1) => n\n          |  case _ => 0\n          |}".stripMargin

        fixedVarInAlternative =
            "|def g(pair: (Int,Int)): Int = pair match {\n          |  case (1, n) => n\n          |  case (n, 1) => n\n          |  case _ => 0\n          |}".stripMargin

        i"|Variables are not allowed within alternate pattern matches. You can workaround\n        |this issue by adding additional cases for each alternative. For example, the\n        |illegal function:\n        |\n        |{varInAlternative}\n        |could be implemented by moving each alternative into a separate case:\n        |\n        |{fixedVarInAlternative}"

open class IdentifierExpected(identifier: String)(using Context) extends SyntaxMsg(IdentifierExpectedID):
    open def msg(using Context) = "identifier expected"

    open def explain(using Context) =
        wrongIdentifier = i"def foo: {identifier} = {{...}}"
        validIdentifier = i"def foo = {{...}}"
        i"|An identifier expected, but {identifier} found. This could be because\n        |{identifier} is not a valid identifier. As a workaround, the compiler could\n        |infer the type for you. For example, instead of:\n        |\n        |{wrongIdentifier}\n        |\n        |Write your code like:\n        |\n        |{validIdentifier}\n        |\n        |"

open class AuxConstructorNeedsNonImplicitParameter()(using ctx: Context) extends SyntaxMsg(AuxConstructorNeedsNonImplicitParameterID):
    open def msg(using Context) = "Auxiliary constructor needs non-implicit parameter list"

    open def explain(using Context) =
        i"|Only the primary constructor is allowed an {hl("implicit")} parameter list;\n        |auxiliary constructors need non-implicit parameter lists. When a primary\n        |constructor has an implicit argslist, auxiliary constructors that call the\n        |primary constructor must specify the implicit value.\n        |\n        |To resolve this issue check for:\n        | - Forgotten parenthesis on {hl("this")} ({hl("def this() = { ... }")})\n        | - Auxiliary constructors specify the implicit value\n        |"

open class IllegalLiteral(ambiguous: Boolean = False)(using Context) extends SyntaxMsg(IllegalLiteralID):
    open def msg(using Context) = if ambiguous: "Ambiguous literal" else: "Illegal literal"

    open def explain(using Context) =
        if ambiguous:
            i"|`{hl("-42.abs")}` does not parse the same as `{hl("-n.abs")}`.\n        |For clarity, write `{hl("(-42).abs")}` instead.\n        |The literal can be rewritten automatically under -rewrite.\n        |"
        else:
            i"|Available literals can be divided into several groups:\n        | - Integer literals: 0, 21, 0xFFFFFFFF, -42L\n        | - Floating Point Literals: 0.0, 1e30f, 3.14159f, 1.0e-100, .1\n        | - Boolean Literals: true, false\n        | - Character Literals: 'a', '\\u0041', '\\n'\n        | - String Literals: \"Hello, World!\"\n        | - null\n        |"

open class LossyWideningConstantConversion(sourceType: Type, targetType: Type)(using Context) extends Message(LossyWideningConstantConversionID):
    open def kind = MessageKind.LossyConversion

    open def msg(using Context) =
        if targetType.isRef(defn.LongClass) and sourceType.isRef(defn.IntClass):
            i"|Literal produces a different {targetType} value compared to conversion.\n          |Write `.to{targetType}` for conversion, or use `L` suffix to silence this warning."
        else:
            i"|Widening conversion from {sourceType} to {targetType} loses precision.\n          |Write `.to{targetType}` instead."

    open def explain(using Context) = ""

open class PatternMatchExhaustivity(uncoveredCases: Seq[Space], tree: untpd.Match)(using Context) extends Message(PatternMatchExhaustivityID):
    open def kind = MessageKind.PatternMatchExhaustivity
    private val hasMore = uncoveredCases.lengthCompare(6) > 0
    open val uncovered = uncoveredCases.take(6).map(SpaceEngine.display).mkString(", ")

    private val casesWithoutColor =
        inContext(ctx.withoutColors)(uncoveredCases.map(SpaceEngine.display))

    open def msg(using Context) =
        addendum = if hasMore: "(More unmatched cases are elided)" else: ""
        i"|{hl("match")} may not be exhaustive.\n        |\n        |It would fail on pattern case: {uncovered}\n        |{addendum}"

    open def explain(using Context) =
        i"|There are several ways to make the match exhaustive:\n        | - Add missing cases as shown in the warning\n        | - If an extractor always return {hl("Some(...)")}, write {hl("Some[X]")} for its return type\n        | - Add a {hl("case _ => ...")} at the end to match all remaining cases\n        |"

    override open def actions(using Context) =
        endPos = tree.cases.lastOption.map(_.endPos).getOrElse(tree.selector.endPos)

        startColumn =
            tree.cases.lastOption.map(_.startPos.startColumn).getOrElse(tree.selector.startPos.startColumn + 2)

        pathes =
            List:
                ActionPatch(
                    srcPos = endPos,
                    replacement = casesWithoutColor.map(c => indent(s"case {c} => ???", startColumn)).mkString("\n", "\n", "")
                )

        List:
            CodeAction(
                title = s"Insert missing cases ({casesWithoutColor.size})",
                description = `None`,
                patches = pathes
            )

    private def indent(text: String, margin: Int): String = " " * margin + text

open class UncheckedTypePattern(argType: Type, whyNot: String)(using Context) extends PatternMatchMsg(UncheckedTypePatternID):
    open def msg(using Context) =
        i"the type test for {argType} cannot be checked at runtime because {whyNot}"

    open def explain(using Context) =
        i"|Type arguments and type refinements are erased during compile time, thus it's\n        |impossible to check them at run-time.\n        |\n        |You can either replace the type arguments by {hl("_")} or use `@unchecked`.\n        |"

open class MatchCaseUnreachable(why: => String = "")(using Context) extends Message(MatchCaseUnreachableID):
    open def kind = MessageKind.MatchCaseUnreachable
    override #[protected]# open def msg(using Context) = "Unreachable case"
    override #[protected]# open def explain(using Context) = why

open class MatchCaseOnlyNullWarning()(using Context) extends PatternMatchMsg(MatchCaseOnlyNullWarningID):
    open def msg(using Context) =
        i"Unreachable case except for {hl("null")} (if this is intentional, consider writing {hl("case null =>")} instead)."

    open def explain(using Context) = ""

open class MatchableWarning(tp: Type, pattern: Boolean)(using Context) extends TypeMsg(MatchableWarningID):
    open def msg(using Context) =
        kind = if pattern: "pattern selector" else: "value"
        i"{kind} should be an instance of Matchable,\n       |but it has unmatchable type {tp} instead"

    open def explain(using Context) =
        if pattern:
            i"A value of type {tp} cannot be the selector of a match expression\n         |since it is not constrained to be `Matchable`. Matching on unconstrained\n         |values is disallowed since it can uncover implementation details that\n         |were intended to be hidden and thereby can violate paramtetricity laws\n         |for reasoning about programs.\n         |\n         |The restriction can be overridden by appending `.asMatchable` to\n         |the selector value. `asMatchable` needs to be imported from\n         |scala.compiletime. Example:\n         |\n         |    import compiletime.asMatchable\n         |    def f[X](x: X) = x.asMatchable match {{ ... }}"
        else:
            i"The value can be converted to a `Matchable` by appending `.asMatchable`.\n         |`asMatchable` needs to be imported from scala.compiletime."

open class SeqWildcardPatternPos()(using Context) extends SyntaxMsg(SeqWildcardPatternPosID):
    open def msg(using Context) = i"{hl("*")} can be used only for last argument"

    open def explain(using Context) =
        code =
            "def sumOfTheFirstTwo(list: List[Int]): Int = list match {\n        |  case List(first, second, x*) => first + second\n        |  case _ => 0\n        |}"

        i"|Sequence wildcard pattern is expected at the end of an argument list.\n        |This pattern matches any remaining elements in a sequence.\n        |Consider the following example:\n        |\n        |{code}\n        |\n        |Calling:\n        |\n        |{hl("sumOfTheFirstTwo(List(1, 2, 10))")}\n        |\n        |would give 3 as a result"

open class IllegalStartOfSimplePattern()(using Context) extends SyntaxMsg(IllegalStartOfSimplePatternID):
    open def msg(using Context) = "pattern expected"

    open def explain(using Context) =
        sipCode = "def f(x: Int, y: Int) = x match\n        |    case `y` => ...".stripMargin

        constructorPatternsCode =
            "case class Person(name: String, age: Int)\n        |\n        |  def test(p: Person) = p match\n        |    case Person(name, age) => ...".stripMargin

        tuplePatternsCode =
            "def swap(tuple: (String, Int)): (Int, String) = tuple match\n        |    case (text, number) => (number, text)".stripMargin

        patternSequencesCode =
            "def getSecondValue(list: List[Int]): Int = list match\n        |    case List(_, second, x*) => second\n        |    case _ => 0".stripMargin

        i"|Simple patterns can be divided into several groups:\n        |- Variable Patterns: {hl("case x => ...")} or {hl("case _ => ...")}\n        |  It matches any value, and binds the variable name to that value.\n        |  A special case is the wild-card pattern _ which is treated as if it was a fresh\n        |  variable on each occurrence.\n        |\n        |- Typed Patterns: {hl("case x: Int => ...")} or {hl("case _: Int => ...")}\n        |  This pattern matches any value matched by the specified type; it binds the variable\n        |  name to that value.\n        |\n        |- Given Patterns: {hl("case given ExecutionContext => ...")}\n        |  This pattern matches any value matched by the specified type; it binds a {hl("given")}\n        |  instance with the same type to that value.\n        |\n        |- Literal Patterns: {hl("case 123 => ...")} or {hl("case 'A' => ...")}\n        |  This type of pattern matches any value that is equal to the specified literal.\n        |\n        |- Stable Identifier Patterns:\n        |\n        |  {hl(sipCode)}\n        |\n        |  the match succeeds only if the x argument and the y argument of f are equal.\n        |\n        |- Constructor Patterns:\n        |\n        |  {hl(constructorPatternsCode)}\n        |\n        |  The pattern binds all object's fields to the variable names (name and age, in this\n        |  case).\n        |\n        |- Tuple Patterns:\n        |\n        |  {hl(tuplePatternsCode)}\n        |\n        |  Calling:\n        |\n        |  {hl("swap((\"Luftballons\", 99))")}\n        |\n        |  would give {hl("(99, \"Luftballons\")")} as a result.\n        |\n        |- Pattern Sequences:\n        |\n        |  {hl(patternSequencesCode)}\n        |\n        |  Calling:\n        |\n        |  {hl("getSecondValue(List(1, 10, 2))")}\n        |\n        |  would give 10 as a result.\n        |  This pattern is possible because a companion object for the List class has a method\n        |  with the following signature:\n        |\n        |  {hl("def unapplySeq[A](x: List[A]): Some[List[A]]")}\n        |"

open class PkgDuplicateSymbol(existing: Symbol)(using Context) extends NamingMsg(PkgDuplicateSymbolID):
    open def msg(using Context) = i"Trying to define package with same name as {existing}"
    open def explain(using Context) = ""

open class ExistentialTypesNoLongerSupported()(using Context) extends SyntaxMsg(ExistentialTypesNoLongerSupportedID):
    open def msg(using Context) =
        i"|Existential types are no longer supported -\n        |use a wildcard or dependent type instead"

    open def explain(using Context) =
        i"|The use of existential types is no longer supported.\n        |\n        |You should use a wildcard or dependent type instead.\n        |\n        |For example:\n        |\n        |Instead of using {hl("forSome")} to specify a type variable\n        |\n        |{hl("List[T forSome { type T }]")}\n        |\n        |Try using a wildcard type variable\n        |\n        |{hl("List[?]")}\n        |"

open class UnboundWildcardType()(using Context) extends SyntaxMsg(UnboundWildcardTypeID):
    open def msg(using Context) = "Unbound wildcard type"

    open def explain(using Context) =
        i"|The wildcard type syntax ({hl("_")}) was used where it could not be bound.\n        |Replace {hl("_")} with a non-wildcard type. If the type doesn't matter,\n        |try replacing {hl("_")} with {hl("Any")}.\n        |\n        |Examples:\n        |\n        |- Parameter lists\n        |\n        |  Instead of:\n        |    {hl("def foo(x: _) = ...")}\n        |\n        |  Use {hl("Any")} if the type doesn't matter:\n        |    {hl("def foo(x: Any) = ...")}\n        |\n        |- Type arguments\n        |\n        |  Instead of:\n        |    {hl("val foo = List[?](1, 2)")}\n        |\n        |  Use:\n        |    {hl("val foo = List[Int](1, 2)")}\n        |\n        |- Type bounds\n        |\n        |  Instead of:\n        |    {hl("def foo[T <: _](x: T) = ...")}\n        |\n        |  Remove the bounds if the type doesn't matter:\n        |    {hl("def foo[T](x: T) = ...")}\n        |\n        |- {hl("val")} and {hl("def")} types\n        |\n        |  Instead of:\n        |    {hl("val foo: _ = 3")}\n        |\n        |  Use:\n        |    {hl("val foo: Int = 3")}\n        |"

open class OverridesNothing(member: Symbol)(using Context) extends DeclarationMsg(OverridesNothingID):
    open def msg(using Context) = i"{member} overrides nothing"

    open def explain(using Context) =
        i"|There must be a field or method with the name {member.name} in a super\n        |class of {member.owner} to override it. Did you misspell it?\n        |Are you extending the right classes?\n        |"

open class OverridesNothingButNameExists(member: Symbol, existing: List[Denotations.SingleDenotation])(using Context) extends DeclarationMsg(OverridesNothingButNameExistsID):
    open def msg(using Context) =
        what =
            if not existing.exists(_.symbol.hasTargetName(member.targetName)): "target name" else: "signature"

        i"{member} has a different {what} than the overridden declaration"

    open def explain(using Context) =
        val existingDecl: String = existing.map(_.showDcl).mkString("  \n")
        i"|There must be a non-final field or method with the name {member.name} and the\n        |same parameter list in a super class of {member.owner} to override it.\n        |\n        |  {member.showDcl}\n        |\n        |The super classes of {member.owner} contain the following members\n        |named {member.name}:\n        |  {existingDecl}\n        |"

open class OverrideError(core: Context ?=> String, base: Type, member: Symbol, other: Symbol, memberTp: Type, otherTp: Type)(using Context) extends DeclarationMsg(OverrideErrorID), NoDisambiguation:
    withDisambiguation(Disambiguation.AllExcept(List(member.name.toString)))

    open def msg(using Context) =
        isConcreteOverAbstract =
            other.owner.isSubClass(member.owner) and other.`is`(Deferred) and not member.`is`(Deferred)

        def addendum =
            if isConcreteOverAbstract:
                i"|\n            |(Note that {err.infoStringWithLocation(other, base)} is abstract,\n            |and is therefore overridden by concrete {err.infoStringWithLocation(member, base)})"
            else: ""

        i"error overriding {delay(err.infoStringWithLocation(other, base))};\n        |  {delay(err.infoString(member, base, showLocation = member.owner != base.typeSymbol))} {core}{addendum}"

    override open def canExplain = memberTp.exists and otherTp.exists
    open def explain(using Context) = if canExplain: err.whyNoMatchStr(memberTp, otherTp) else: ""

open class ForwardReferenceExtendsOverDefinition(value: Symbol, definition: Symbol)(using Context) extends ReferenceMsg(ForwardReferenceExtendsOverDefinitionID):
    extension (sym: Symbol) open def srcLine = sym.line + 1

    open def msg(using Context) =
        ref =
            if value != definition: i"{definition.name} (defined on line {definition.srcLine})"
            else: i"{definition.name}"

        i"forward reference to {ref} extends over the definition of {value.name} (on line {value.srcLine})"

    open def explain(using Context) =
        i"|{definition.name} is used before you define it, and the definition of {value.name}\n        |appears between that use and the definition of {definition.name}.\n        |\n        |Forward references are allowed only if there are no value definitions between\n        |the reference and the definition that is referred to.\n        |Specifically, any statement between the reference and the definition\n        |cannot be a variable definition, and if it's a value definition, it must be lazy.\n        |\n        |Define {definition.name} before it is used,\n        |or move the definition of {value.name} so it does not appear between\n        |the declaration of {definition.name} and its use,\n        |or define {value.name} as lazy.\n        |"

open class ExpectedTokenButFound(expected: Token, found: Token, prefix: String = "", suffix: String = "")(using Context) extends SyntaxMsg(ExpectedTokenButFoundID):
    private def foundText = showToken(found)

    open def msg(using Context) =
        expectedText = if (Tokens.isIdentifier(expected)): "an identifier" else: showToken(expected)
        i"{prefix}{expectedText} expected, but {foundText} found{suffix}"

    open def explain(using Context) =
        if (Tokens.isIdentifier(expected) and Tokens.isKeyword(found)):
            s"\n        |If you want to use {foundText} as identifier, you may put it in backticks: `{Tokens.tokenString(found)}`.".stripMargin
        else: ""

open class ExpectedTokenButFoundSoftKeyword(expected: Token, found: Token, soft: Name, advice: String = "")(using Context) extends SyntaxMsg(ExpectedTokenButFoundID):
    open def addendum = if not advice.isEmpty: s"\n{advice}" else: advice

    open def msg(using Context) =
        expectedText = if Tokens.isIdentifier(expected): "an identifier" else: Tokens.showToken(expected)

        what =
            if Tokens.isIdentifier(found) or expected == Tokens.COLONop: "an identifier"
            else: "the soft keyword"

        s"{expectedText} expected, but {Tokens.showToken(found)} found\n       |The soft keyword `{soft}` was taken as {what} in this context.{addendum}".stripMargin

    open def explain(using Context) =
        s"The soft keyword `{soft}` has special meaning only in certain contexts."
end ExpectedTokenButFoundSoftKeyword

open class MixedLeftAndRightAssociativeOps(op1: Name, op2: Name | Null, op2LeftAssoc: Boolean)(using Context) extends SyntaxMsg(MixedLeftAndRightAssociativeOpsID):
    open def msg(using Context) =
        val op1Asso: String =
            if (op2LeftAssoc): "which is right-associative" else: "which is left-associative"

        val op2Asso: String =
            if (op2LeftAssoc): "which is left-associative" else: "which is right-associative"

        i"{op1} ({op1Asso}) and {op2} ({op2Asso}) have same precedence and may not be mixed"

    open def explain(using Context) =
        s"|The operators {op1} and {op2} are used as infix operators in the same expression,\n        |but they bind to different sides:\n        |{op1} is applied to the operand to its {if (op2LeftAssoc): "right" else: "left"}\n        |{op2} is applied to the operand to its {if (op2LeftAssoc): "left" else: "right"}\n        |As both have the same precedence the compiler can't decide which to apply first.\n        |\n        |You may use parenthesis to make the application order explicit,\n        |or use method application syntax operand1.{op1}(operand2).\n        |\n        |Operators ending in a colon {hl(":")} are right-associative. All other operators are left-associative.\n        |\n        |Infix operator precedence is determined by the operator's first character. Characters are listed\n        |below in increasing order of precedence, with characters on the same line having the same precedence.\n        |  (all letters)\n        |  |\n        |  ^\n        |  &\n        |  = !\n        |  < >\n        |  :\n        |  + -\n        |  * / %\n        |  (all other special characters)\n        |Operators starting with a letter have lowest precedence, followed by operators starting with `|`, etc.\n        |".stripMargin

open class CantInstantiateAbstractClassOrTrait(cls: Symbol, isTrait: Boolean)(using Context) extends TypeMsg(CantInstantiateAbstractClassOrTraitID):
    private val traitOrAbstract = if (isTrait): "a trait" else: "abstract"
    open def msg(using Context) = i"{cls.name} is {traitOrAbstract}; it cannot be instantiated"

    open def explain(using Context) =
        i"|Abstract classes and traits need to be extended by a concrete class or object\n        |to make their functionality accessible.\n        |\n        |You may want to create an anonymous class extending {cls.name} with\n        |  {s"class {cls.name} {{ }}"}\n        |\n        |or add a companion object with\n        |  {s"object {cls.name} extends {cls.name}"}\n        |\n        |You need to implement any abstract members in both cases.\n        |"

open class UnreducibleApplication(tycon: Type)(using Context) extends TypeMsg(UnreducibleApplicationID):
    open def msg(using Context) =
        i"unreducible application of higher-kinded type {tycon} to wildcard arguments"

    open def explain(using Context) =
        i"|An abstract type constructor cannot be applied to wildcard arguments.\n        |Such applications are equivalent to existential types, which are not\n        |supported in Scala 3."

open class OverloadedOrRecursiveMethodNeedsResultType(open val ex: CyclicReference)(using Context) extends CyclicMsg(OverloadedOrRecursiveMethodNeedsResultTypeID):
    open def msg(using Context) = i"Overloaded or recursive {cycleSym} needs return type{context}"

    open def explain(using Context) =
        i"Case 1: {cycleSym} is overloaded\n        |If there are multiple methods named {cycleSym} and at least one definition of\n        |it calls another, you need to specify the calling method's return type.\n        |\n        |Case 2: {cycleSym} is recursive\n        |If {cycleSym} calls itself on any path (even through mutual recursion), you need to specify the return type\n        |of {cycleSym} or of a definition it's mutually recursive with.\n        |"

open class RecursiveValueNeedsResultType(open val ex: CyclicReference)(using Context) extends CyclicMsg(RecursiveValueNeedsResultTypeID):
    open def msg(using Context) = i"Recursive {cycleSym} needs type{context}"

    open def explain(using Context) =
        i"The definition of {cycleSym} is recursive and you need to specify its type.\n        |"

open class CyclicReferenceInvolving(open val ex: CyclicReference)(using Context) extends CyclicMsg(CyclicReferenceInvolvingID):
    open def msg(using Context) =
        where = if ex.denot.exists: s" involving {ex.denot}" else: ""
        i"Cyclic reference{where}{context}"

    open def explain(using Context) =
        i"|{ex.denot} is declared as part of a cycle which makes it impossible for the\n        |compiler to decide upon {ex.denot.name}'s type.\n        |To avoid this error, try giving {ex.denot.name} an explicit type.\n        |"

open class CyclicReferenceInvolvingImplicit(open val ex: CyclicReference)(using Context) extends CyclicMsg(CyclicReferenceInvolvingImplicitID):
    open def msg(using Context) = i"Cyclic reference involving implicit {cycleSym}{context}"

    open def explain(using Context) =
        i"|{cycleSym} is declared as part of a cycle which makes it impossible for the\n        |compiler to decide upon {cycleSym.name}'s type.\n        |This might happen when the right hand-side of {cycleSym}'s definition involves an implicit search.\n        |To avoid this error, try giving {cycleSym.name} an explicit type.\n        |"

open class SuperQualMustBeParent(qual: untpd.Ident, cls: ClassSymbol)(using Context) extends ReferenceMsg(SuperQualMustBeParentID):
    open def msg(using Context) = i"|{qual} does not name a parent of {cls}"

    open def explain(using Context) =
        val parents: Seq[String] = (cls.info.parents `map` (_.typeSymbol.name.show)).sorted
        i"|When a qualifier {hl("T")} is used in a {hl("super")} prefix of the form {hl("C.super[T]")},\n        |{hl("T")} must be a parent type of {hl("C")}.\n        |\n        |In this case, the parents of {cls} are:\n        |{parents.mkString("  - ", "\n  - ", "")}\n        |"

open class VarArgsParamMustComeLast()(using Context) extends SyntaxMsg(VarArgsParamMustComeLastID):
    open def msg(using Context) = i"{hl("varargs")} parameter must come last"

    open def explain(using Context) =
        i"|The {hl("varargs")} field must be the last field in the method signature.\n        |Attempting to define a field in a method signature after a {hl("varargs")} field is an error.\n        |"

open class VarArgsParamCannotBeGiven(isGiven: Boolean)(using Context) extends SyntaxMsg(VarArgsParamCannotBeGivenID):
    open def msg(using Context) =
        i"repeated parameters are not allowed in a {if isGiven: "using" else: "implicit"} clause"

    open def explain(using Context) =
        "It is not possible to define a given with a repeated parameter type. This hypothetical given parameter could always be satisfied by providing 0 arguments, which defeats the purpose of a given argument."

from .typer.Typer import BindingPrec

open class ConstrProxyShadows(proxy: TermRef, shadowed: Type, shadowedIsApply: Boolean)(using Context) extends ReferenceMsg(ConstrProxyShadowsID), NoDisambiguation:
    open def clsString(using Context) = proxy.symbol.companionClass.showLocated
    open def shadowedString(using Context) = shadowed.termSymbol.showLocated
    open def appClause = if shadowedIsApply: " the apply method of" else: ""
    open def appSuffix = if shadowedIsApply: ".apply" else: ""

    open def msg(using Context) =
        i"Reference to constructor proxy for {clsString}\n       |shadows outer reference to {shadowedString}\n       |\n       |The instance needs to be created with an explicit `new`."

    open def explain(using Context) =
        i"There is an ambiguity in the meaning of the call\n       |\n       |   {proxy.symbol.name}(...)\n       |\n       |It could mean creating an instance of {clsString} with\n       |\n       |   new {proxy.symbol.companionClass.name}(...)\n       |\n       |Or it could mean calling{appClause} {shadowedString} as in\n       |\n       |   {shadowed.termSymbol.name}{appSuffix}(...)\n       |\n       |To disambiguate, use an explicit `new` if you mean the former,\n       |or use a full prefix for {shadowed.termSymbol.name} if you mean the latter."
end ConstrProxyShadows

open class AmbiguousReference(open val name: Name, open val newPrec: BindingPrec, open val prevPrec: BindingPrec, open val prevCtx: Context, isExtension: => Boolean = False)(using Context) extends ReferenceMsg(AmbiguousReferenceID), NoDisambiguation:
    open def isExtensionMethod = isExtension

    open def bindingString(prec: BindingPrec, whereFound: Context, qualifier: String = "")(using Context) =
        """ A string which explains how something was bound; Depending on `prec` this is either
                imported by <tree>
            or  defined in <symbol>
        """
        howVisible =
            match prec:
            case BindingPrec.Definition: "defined"
            case BindingPrec.Inheritance: "inherited"
            case BindingPrec.NamedImport: "imported by name"
            case BindingPrec.WildImport: "imported"
            case BindingPrec.PackageClause: "found"
            case BindingPrec.NothingBound: assert(False)

        if (prec.isImportPrec): i"{howVisible}{qualifier} by {whereFound.importInfo}"
        else: i"{howVisible}{qualifier} in {whereFound.owner.skipLocalDummy}"

    open def importHint =
        if (newPrec == BindingPrec.NamedImport or newPrec == BindingPrec.WildImport) and prevPrec == newPrec and isExtension:
            i"\n\n Hint: This error may arise if extension method `{name}` is called as a normal method."
        else: ""

    open def msg(using Context) =
        i"|Reference to {name} is ambiguous.\n        |It is both {bindingString(newPrec, ctx)}\n        |and {bindingString(prevPrec, prevCtx, " subsequently")}{importHint}"

    open def explain(using Context) =
        precedent =
            if newPrec == prevPrec:
                "two name bindings of equal precedence\n        |were introduced in the same scope.".stripMargin
            else:
                "a name binding of lower precedence\n        |in an inner scope cannot shadow a binding with higher precedence in\n        |an outer scope.".stripMargin

        i"|The identifier {name} is ambiguous because {precedent}\n        |\n        |The precedence of the different kinds of name bindings, from highest to lowest, is:\n        | - Definitions in an enclosing scope\n        | - Inherited definitions and top-level definitions in packages\n        | - Names introduced by import of a specific name\n        | - Names introduced by wildcard import\n        | - Definitions from packages in other files\n        |Note:\n        | - As a rule, definitions take precedence over imports.\n        | - Definitions in an enclosing scope take precedence over inherited definitions,\n        |   which can result in ambiguities in nested classes.\n        | - When importing, you can avoid naming conflicts by renaming:\n        |   {hl("import")} scala.{{{name} as {name.show}Tick}}\n        |"

open class MethodDoesNotTakeParameters(tree: tpd.Tree)(using Context) extends TypeMsg(MethodDoesNotTakeParametersId):
    open def methodSymbol(using Context): Symbol =
        def recur(t: tpd.Tree): Symbol =
            sym = tpd.methPart(t).symbol
            if sym == defn.Any_typeCast:
                match t:
                case TypeApply(Select(qual, _), _): recur(qual)
                case _: sym
            else: sym

        recur(tree)

    open def msg(using Context) =
        more = if (tree.isInstanceOf[tpd.Apply]): " more" else: ""
        meth = methodSymbol
        methStr = if (meth.exists): meth.showLocated else: "expression"
        i"{methStr} does not take{more} parameters"

    open def explain(using Context) =
        isNullary = methodSymbol.info.isInstanceOf[ExprType]
        addendum = if (isNullary): "\nNullary methods may not be called with parenthesis" else: ""
        "You have specified more parameter lists than defined in the method definition(s)." + addendum

open class AmbiguousOverload(tree: tpd.Tree, open val alternatives: List[SingleDenotation], pt: Type, addendum: String = "")(using ctx: Context) extends ReferenceMsg(AmbiguousOverloadID), NoDisambiguation:
    private def all = if (alternatives.length == 2): "both" else: "all"

    open def msg(using Context) =
        i"|Ambiguous overload. The {err.overloadedAltsStr(alternatives)}\n        |{all} match {err.expectedTypeStr(pt)}{addendum}"

    open def explain(using Context) =
        i"|There are {alternatives.length} methods that could be referenced as the compiler knows too little\n        |about the expected type.\n        |You may specify the expected type e.g. by\n        |- assigning it to a value with a specified type, or\n        |- adding a type ascription as in {hl("instance.myMethod: String => Int")}\n        |"

open class AmbiguousExtensionMethod(tree: untpd.Tree, expansion1: tpd.Tree, expansion2: tpd.Tree)(using Context) extends ReferenceMsg(AmbiguousExtensionMethodID), NoDisambiguation:
    open def msg(using Context) =
        i"Ambiguous extension methods:\n       |both {expansion1}\n       |and  {expansion2}\n       |are possible expansions of {tree}"

    open def explain(using Context) = ""

open class ReassignmentToVal(name: Name, pt: Type)(using Context) extends TypeMsg(ReassignmentToValID):
    open def booleanExpected = pt.isRef(defn.BooleanClass)

    open def booleanNote =
        if booleanExpected: ". Maybe you meant to write an equality test using `==`?" else: ""

    open def msg(using Context) = i"Reassignment to val {name}{booleanNote}"

    open def explain(using Context) =
        if booleanExpected:
            i"An equality test is written \"x == y\" using `==`. A single `=` stands\n         |for assigment, where a variable on the left gets a new value on the right.\n         |This is only permitted if the variable is declared with `var`."
        else:
            i"You can not assign a new value to {name} as values can't be changed.\n         |Reassigment is only permitted if the variable is declared with `var`."

open class TypeDoesNotTakeParameters(tpe: Type, params: List[untpd.Tree])(using Context) extends TypeMsg(TypeDoesNotTakeParametersID):
    private def fboundsAddendum(using Context) =
        if tpe.typeSymbol.isAllOf(Provisional | TypeParam):
            "\n(Note that F-bounds of type parameters may not be type lambdas)"
        else: ""

    open def msg(using Context) = i"{tpe} does not take type parameters{fboundsAddendum}"

    open def explain(using Context) =
        ps =
            if (params.size == 1): s"a type parameter {params.head}"
            else: s"type parameters {params.map(_.show).mkString(", ")}"

        i"You specified {NoColor(ps)} for {tpe}, which is not\n        |declared to take any.\n        |"

open class VarValParametersMayNotBeCallByName(name: TermName, mutable: Boolean)(using Context) extends SyntaxMsg(VarValParametersMayNotBeCallByNameID):
    open def varOrVal = if mutable: hl("var") else: hl("val")
    open def msg(using Context) = s"{varOrVal} parameters may not be call-by-name"

    open def explain(using Context) =
        i"{hl("var")} and {hl("val")} parameters of classes and traits may no be call-by-name. In case you\n        |want the parameter to be evaluated on demand, consider making it just a parameter\n        |and a {hl("def")} in the class such as\n        |  {s"class MyClass({name}Tick: => String) {{"}\n        |  {s"  def {name}() = {name}Tick"}\n        |  {hl("}")}\n        |"

open class MissingTypeParameterFor(tpe: Type)(using Context) extends SyntaxMsg(MissingTypeParameterForID):
    open def msg(using Context) =
        if tpe.derivesFrom(defn.AnyKindClass): i"{tpe} cannot be used as a value type"
        else: i"Missing type parameter for {tpe}"

    open def explain(using Context) = ""

open class MissingTypeParameterInTypeApp(tpe: Type)(using Context) extends TypeMsg(MissingTypeParameterInTypeAppID):
    open def numParams = tpe.typeParams.length
    open def parameters = if (numParams == 1): "parameter" else: "parameters"
    open def msg(using Context) = i"Missing type {parameters} for {tpe}"

    open def explain(using Context) =
        i"A fully applied type is expected but {tpe} takes {numParams} {parameters}"

open class MissingArgument(pname: Name, methString: String)(using Context) extends TypeMsg(MissingArgumentID):
    open def msg(using Context) =
        if pname.firstPart.contains(c'$'): s"not enough arguments for {methString}"
        else: s"missing argument for parameter {pname} of {methString}"

    open def explain(using Context) = ""

open class MissingImplicitParameterInEmptyArguments(pname: Name, methString: String)(using Context) extends MissingArgument(pname, methString):
    override open def msg(using Context) =
        mv = MigrationVersion.ImplicitParamsWithoutUsing
        super.msg.concat(Message.rewriteNotice("This code", mv.patchFrom))  # patch emitted up the stack

    override open def explain(using Context) =
        "Old-style implicit argument lists may be omitted but not empty; this syntax was corrected in 3.7."

open class MissingArgumentList(method: String, sym: Symbol)(using Context) extends TypeMsg(MissingArgumentListID):
    open def msg(using Context) =
        symDcl = if sym.exists: "\n\n  " + hl(sym.showDcl(using ctx.withoutColors)) else: ""
        i"missing argument list for {method}{symDcl}"

    open def explain(using Context) =
        i"Unapplied methods are only converted to functions when a function type is expected."

open class DoesNotConformToBound(tpe: Type, which: String, bound: Type)(using Context) extends TypeMismatchMsg(if which == "lower": bound else: tpe, if which == "lower": tpe else: bound)(DoesNotConformToBoundID):
    private def isBounds =
        match tpe:
        case TypeBounds(lo, hi): lo `ne` hi
        case _: False

    override open def canExplain = not isBounds

    open def msg(using Context) =
        if isBounds: i"Type argument {tpe} does not overlap with {which} bound {bound}"
        else: i"Type argument {tpe} does not conform to {which} bound {bound}"

open class DoesNotConformToSelfType(category: String, selfType: Type, cls: Symbol, otherSelf: Type, relation: String, other: Symbol)(using ctx: Context) extends TypeMismatchMsg(selfType, otherSelf)(DoesNotConformToSelfTypeID):
    open def msg(using Context) =
        i"{category}: self type {selfType} of {cls} does not conform to self type {otherSelf}\n                |of {relation} {other}"

open class DoesNotConformToSelfTypeCantBeInstantiated(tp: Type, selfType: Type)(using ctx: Context) extends TypeMismatchMsg(tp, selfType)(DoesNotConformToSelfTypeCantBeInstantiatedID):
    open def msg(using Context) =
        i"{tp} does not conform to its self type {selfType}; cannot be instantiated"

open class IllegalParameterInit(found: Type, expected: Type, param: Symbol, cls: Symbol)(using Context) extends TypeMismatchMsg(found, expected)(IllegalParameterInitID):
    open def msg(using Context) =
        i"illegal parameter initialization of {param}.\n        |\n        |  The argument passed for {param} has type: {found}\n        |  but {cls} expects {param} to have type: {expected}"

open class AbstractMemberMayNotHaveModifier(sym: Symbol, flag: FlagSet)(using ctx: Context) extends SyntaxMsg(AbstractMemberMayNotHaveModifierID):
    open def msg(using Context) = i"{hl("abstract")} {sym} may not have `{flag.flagsString}` modifier"
    open def explain(using Context) = ""

open class TypesAndTraitsCantBeImplicit()(using Context) extends SyntaxMsg(TypesAndTraitsCantBeImplicitID):
    open def msg(using Context) = i"{hl("implicit")} modifier cannot be used for types or traits"
    open def explain(using Context) = ""

open class OnlyClassesCanBeAbstract(sym: Symbol)(using ctx: Context) extends SyntaxMsg(OnlyClassesCanBeAbstractID):
    open def explain(using Context) = ""

    open def msg(using Context) =
        i"{hl("abstract")} modifier can be used only for classes; it should be omitted for abstract members"

open class AbstractOverrideOnlyInTraits(sym: Symbol)(using ctx: Context) extends SyntaxMsg(AbstractOverrideOnlyInTraitsID):
    open def msg(using Context) =
        i"{hl("abstract override")} modifier only allowed for members of traits"

    open def explain(using Context) = ""

open class TraitsMayNotBeFinal(sym: Symbol)(using ctx: Context) extends SyntaxMsg(TraitsMayNotBeFinalID):
    open def msg(using Context) = i"{sym} may not be {hl("final")}"

    open def explain(using Context) =
        "A trait can never be final since it is abstract and must be extended to be useful."

open class NativeMembersMayNotHaveImplementation(sym: Symbol)(using ctx: Context) extends SyntaxMsg(NativeMembersMayNotHaveImplementationID):
    open def msg(using Context) = i"{hl("@native")} members may not have an implementation"
    open def explain(using Context) = ""

open class TraitMayNotDefineNativeMethod(sym: Symbol)(using ctx: Context) extends SyntaxMsg(TraitMayNotDefineNativeMethodID):
    open def msg(using Context) = i"A trait cannot define a {hl("@native")} method."
    open def explain(using Context) = ""

open class OnlyClassesCanHaveDeclaredButUndefinedMembers(sym: Symbol)(using ctx: Context) extends SyntaxMsg(OnlyClassesCanHaveDeclaredButUndefinedMembersID):
    open def msg(using Context) =
        i"Declaration of {sym} not allowed here: only classes can have declared but undefined members"

    open def explain(using Context) =
        if sym.isMutableVarOrAccessor: "Note that variables need to be initialized to be defined." else: ""

open class CannotExtendAnyVal(sym: Symbol)(using Context) extends SyntaxMsg(CannotExtendAnyValID):
    open def msg(using Context) = i"{sym} cannot extend {hl("AnyVal")}"

    open def explain(using Context) =
        if sym.`is`(Trait):
            i"Only classes (not traits) are allowed to extend {hl("AnyVal")}, but traits may extend\n          |{hl("Any")} to become {Green("\"universal traits\"")} which may only have {hl("def")} members.\n          |Universal traits can be mixed into classes that extend {hl("AnyVal")}.\n          |"
        else if sym.`is`(Module):
            i"Only classes (not objects) are allowed to extend {hl("AnyVal")}.\n          |"
        else: ""

open class CannotExtendJavaEnum(sym: Symbol)(using Context) extends SyntaxMsg(CannotExtendJavaEnumID):
    open def msg(using Context) =
        i"{sym} cannot extend {hl("java.lang.Enum")}: only enums defined with the {hl("enum")} syntax can"

    open def explain(using Context) = ""

open class CannotExtendContextFunction(sym: Symbol)(using Context) extends SyntaxMsg(CannotExtendFunctionID):
    open def msg(using Context) = i"{sym} cannot extend a context function class"
    open def explain(using Context) = ""

open class JavaEnumParentArgs(parent: Type)(using Context) extends TypeMsg(JavaEnumParentArgsID):
    open def msg(using Context) =
        i"not enough arguments for constructor Enum: {hl("(name: String, ordinal: Int)")}: {hl(parent.show)}"

    open def explain(using Context) = ""

open class CannotHaveSameNameAs(sym: Symbol, cls: Symbol, reason: CannotHaveSameNameAs.Reason)(using Context) extends NamingMsg(CannotHaveSameNameAsID):
    from .CannotHaveSameNameAs import *

    open def reasonMessage(using Context): String =
        match reason:
        case CannotBeOverridden: "class definitions cannot be overridden"
        case DefinedInSelf(_self_):
            s"cannot define {sym.showKind} member with the same name as a {cls.showKind} member in self reference {_self_.name}.\n          |(Note: this can be resolved by using another name)\n          |".stripMargin

    open def msg(using Context) =
        i"{sym} cannot have the same name as {cls.showLocated} -- " + reasonMessage

    open def explain(using Context) = ""

object CannotHaveSameNameAs:
    sealed trait Reason
    case object CannotBeOverridden extends Reason
    case class DefinedInSelf(_self_ : tpd.ValDef) extends Reason

open class ValueClassesMayNotDefineInner(valueClass: Symbol, inner: Symbol)(using Context) extends SyntaxMsg(ValueClassesMayNotDefineInnerID):
    open def msg(using Context) = i"Value classes may not define an inner class"
    open def explain(using Context) = ""

open class ValueClassesMayNotDefineNonParameterField(valueClass: Symbol, field: Symbol)(using Context) extends SyntaxMsg(ValueClassesMayNotDefineNonParameterFieldID):
    open def msg(using Context) = i"Value classes may not define non-parameter field"
    open def explain(using Context) = ""

open class ValueClassesMayNotDefineASecondaryConstructor(valueClass: Symbol, constructor: Symbol)(using Context) extends SyntaxMsg(ValueClassesMayNotDefineASecondaryConstructorID):
    open def msg(using Context) = i"Value classes may not define a secondary constructor"
    open def explain(using Context) = ""

open class ValueClassesMayNotContainInitalization(valueClass: Symbol)(using Context) extends SyntaxMsg(ValueClassesMayNotContainInitalizationID):
    open def msg(using Context) = i"Value classes may not contain initialization statements"
    open def explain(using Context) = ""

open class ValueClassesMayNotBeAbstract(valueClass: Symbol)(using Context) extends SyntaxMsg(ValueClassesMayNotBeAbstractID):
    open def msg(using Context) = i"Value classes may not be {hl("abstract")}"
    open def explain(using Context) = ""

open class ValueClassesMayNotBeContainted(valueClass: Symbol)(using Context) extends SyntaxMsg(ValueClassesMayNotBeContaintedID):
    private def localOrMember =
        if (valueClass.owner.isTerm): "local class" else: "member of another class"

    open def msg(using Context) = s"Value classes may not be a {localOrMember}"
    open def explain(using Context) = ""

open class ValueClassesMayNotWrapAnotherValueClass(valueClass: Symbol)(using Context) extends SyntaxMsg(ValueClassesMayNotWrapAnotherValueClassID):
    open def msg(using Context) = "A value class may not wrap another user-defined value class"
    open def explain(using Context) = ""

open class ValueClassParameterMayNotBeAVar(valueClass: Symbol, param: Symbol)(using Context) extends SyntaxMsg(ValueClassParameterMayNotBeAVarID):
    open def msg(using Context) = i"A value class parameter may not be a {hl("var")}"
    open def explain(using Context) = i"A value class must have exactly one {hl("val")} parameter."

open class ValueClassNeedsOneValParam(valueClass: Symbol)(using Context) extends SyntaxMsg(ValueClassNeedsExactlyOneValParamID):
    open def msg(using Context) = i"Value class needs one {hl("val")} parameter"
    open def explain(using Context) = ""

open class ValueClassParameterMayNotBeCallByName(valueClass: Symbol, param: Symbol)(using Context) extends SyntaxMsg(ValueClassParameterMayNotBeCallByNameID):
    open def msg(using Context) = s"Value class parameter `{param.name}` may not be call-by-name"
    open def explain(using Context) = ""

open class ValueClassCannotExtendAliasOfAnyVal(valueClass: Symbol, alias: Symbol)(using Context) extends SyntaxMsg(ValueClassCannotExtendAliasOfAnyValID):
    open def msg(using Context) =
        i"A value class cannot extend a type alias ({alias}) of {hl("AnyVal")}"

    open def explain(using Context) = ""

open class SuperCallsNotAllowedInlineable(symbol: Symbol)(using Context) extends SyntaxMsg(SuperCallsNotAllowedInlineableID):
    open def msg(using Context) = i"Super call not allowed in inlineable {symbol}"

    open def explain(using Context) =
        "Method inlining prohibits calling superclass methods, as it may lead to confusion about which super is being called."

open class NotAPath(tp: Type, usage: String)(using Context) extends TypeMsg(NotAPathID):
    open def msg(using Context) =
        i"{tp} is not a valid {usage}, since it is not an immutable path" + inlineParamAddendum

    open def explain(using Context) =
        i"An immutable path is\n        | - a reference to an immutable value, or\n        | - a reference to `this`, or\n        | - a selection of an immutable path with an immutable value."

    open def inlineParamAddendum(using Context) =
        sym = tp.termSymbol
        if sym.isAllOf(Flags.InlineParam):
            i"\n         |Inline parameters are not considered immutable paths and cannot be used as\n         |singleton types.\n         |\n         |Hint: Removing the `inline` qualifier from the `{sym.name}` parameter\n         |may help resolve this issue."
        else: ""

open class WrongNumberOfParameters(tree: untpd.Tree, foundCount: Int, pt: Type, expectedCount: Int)(using Context) extends SyntaxMsg(WrongNumberOfParametersID):
    open def msg(using Context) = s"Wrong number of parameters, expected: {expectedCount}"

    open def explain(using Context) =
        ending = if foundCount == 1: "" else: "s"
        i"The function literal\n       |\n       |    {tree}\n       |\n       |has {foundCount} parameter{ending}. But the expected type\n       |\n       |    {pt}\n       |\n       |requires a function with {expectedCount} parameters."

open class DuplicatePrivateProtectedQualifier()(using Context) extends SyntaxMsg(DuplicatePrivateProtectedQualifierID):
    open def msg(using Context) = "Duplicate private/protected modifier"

    open def explain(using Context) =
        i"It is not allowed to combine `private` and `protected` modifiers even if they are qualified to different scopes"

open class ExpectedStartOfTopLevelDefinition()(using Context) extends SyntaxMsg(ExpectedStartOfTopLevelDefinitionID):
    open def msg(using Context) = "Expected start of definition"

    open def explain(using Context) =
        i"You have to provide either {hl("class")}, {hl("trait")}, {hl("object")}, or {hl("enum")} definitions after modifiers"

open class FinalLocalDef()(using Context) extends SyntaxMsg(FinalLocalDefID):
    open def msg(using Context) = i"The {hl("final")} modifier is not allowed on local definitions"
    open def explain(using Context) = ""

open class NoReturnFromInlineable(owner: Symbol)(using Context) extends SyntaxMsg(NoReturnFromInlineableID):
    open def msg(using Context) = i"No explicit {hl("return")} allowed from inlineable {owner}"

    open def explain(using Context) =
        i"Methods marked with {hl("inline")} modifier may not use {hl("return")} statements.\n        |Instead, you should rely on the last expression's value being\n        |returned from a method.\n        |"

open class ReturnOutsideMethodDefinition(owner: Symbol)(using Context) extends SyntaxMsg(ReturnOutsideMethodDefinitionID):
    open def msg(using Context) = i"{hl("return")} outside method definition"

    open def explain(using Context) =
        i"You used {hl("return")} in {owner}.\n        |{hl("return")} is a keyword and may only be used within method declarations.\n        |"

open class ExtendFinalClass(clazz: Symbol, finalClazz: Symbol)(using Context) extends SyntaxMsg(ExtendFinalClassID):
    open def msg(using Context) = i"{clazz} cannot extend {hl("final")} {finalClazz}"

    open def explain(using Context) =
        i"A class marked with the {hl("final")} keyword cannot be extended"

open class ExpectedTypeBoundOrEquals(found: Token)(using Context) extends SyntaxMsg(ExpectedTypeBoundOrEqualsID):
    open def msg(using Context) =
        i"{hl("=")}, {hl(">:")}, or {hl("<:")} expected, but {showToken(found)} found"

    open def explain(using Context) =
        i"Type parameters and abstract types may be constrained by a type bound.\n        |Such type bounds limit the concrete values of the type variables and possibly\n        |reveal more information about the members of such types.\n        |\n        |A lower type bound {hl("B >: A")} expresses that the type variable {hl("B")}\n        |refers to a supertype of type {hl("A")}.\n        |\n        |An upper type bound {hl("T <: A")} declares that type variable {hl("T")}\n        |refers to a subtype of type {hl("A")}.\n        |"

open class ClassAndCompanionNameClash(cls: Symbol, other: Symbol)(using Context) extends NamingMsg(ClassAndCompanionNameClashID):
    open def msg(using Context) =
        name = cls.name.stripModuleClassSuffix
        i"Name clash: both {cls.owner} and its companion object defines {name}"

    open def explain(using Context) =
        i"|A {cls.kindString} and its companion object cannot both define a {hl("class")}, {hl("trait")} or {hl("object")} with the same name:\n        |  - {cls.owner} defines {cls}\n        |  - {other.owner} defines {other}"

open class TailrecNotApplicable(symbol: Symbol)(using Context) extends SyntaxMsg(TailrecNotApplicableID):
    open def msg(using Context) =
        reason =
            if not symbol.`is`(Method): i"{symbol} isn't a method"
            else if symbol.`is`(Deferred): i"{symbol} is abstract"
            else if not symbol.isEffectivelyFinal:
                i"{symbol} is neither {hl("private")} nor {hl("final")} so can be overridden"
            else: i"{symbol} contains no recursive calls"

        s"TailRec optimisation not applicable, {reason}"

    open def explain(using Context) = ""

open class TailrecNestedCall(definition: Symbol, innerDef: Symbol)(using Context) extends SyntaxMsg(TailrecNestedCallID):
    open def msg(using Context) =
        s"The tail recursive def {definition.name} contains a recursive call inside the non-inlined inner def {innerDef.name}"

    open def explain(using Context) =
        "Tail recursion is only validated and optimised directly in the definition.\n      |Any calls to the recursive method via an inner def cannot be validated as\n      |tail recursive, nor optimised if they are. To enable tail recursion from\n      |inner calls, mark the inner def as inline.\n      |".stripMargin

open class FailureToEliminateExistential(tp: Type, tp1: Type, tp2: Type, boundSyms: List[Symbol], classRoot: Symbol)(using Context) extends Message(FailureToEliminateExistentialID):
    open def kind = MessageKind.Compatibility

    open def msg(using Context) =
        originalType = ctx.printer.dclsText(boundSyms, "; ").show
        i"An existential type that came from a Scala-2 classfile for {classRoot}\n        |cannot be mapped accurately to a Scala-3 equivalent.\n        |original type    : {tp} forSome {originalType}\n        |reduces to       : {tp1}\n        |type used instead: {tp2}\n        |This choice can cause follow-on type errors or hide type errors.\n        |Proceed at own risk."

    open def explain(using Context) =
        i"Existential types in their full generality are no longer supported.\n        |Scala-3 does applications of class types to wildcard type arguments.\n        |Other forms of existential types that come from Scala-2 classfiles\n        |are only approximated in a best-effort way."

open class OnlyFunctionsCanBeFollowedByUnderscore(tp: Type, tree: untpd.PostfixOp)(using Context) extends SyntaxMsg(OnlyFunctionsCanBeFollowedByUnderscoreID):
    open def msg(using Context) =
        i"Only function types can be followed by {hl("_")} but the current expression has type {tp}"

    open def explain(using Context) =
        i"The syntax {hl("x _")} is no longer supported if {hl("x")} is not a function.\n        |To convert to a function value, you need to explicitly write {hl("() => x")}"

    override open def actions(using Context) =
        val untpd.PostfixOp(qual, Ident(nme.WILDCARD)) = (tree: @unchecked)
        List:
            CodeAction(
                title = "Rewrite to function value",
                description = `None`,
                patches = List(ActionPatch(SourcePosition(tree.source, Span(tree.span.start)), "(() => "), ActionPatch(SourcePosition(tree.source, Span(qual.span.end, tree.span.end)), ")"))
            )

open class MissingEmptyArgumentList(method: String, tree: tpd.Tree)(using Context) extends SyntaxMsg(MissingEmptyArgumentListID):
    open def msg(using Context) = i"{method} must be called with {hl("()")} argument"

    open def explain(using Context) =
        codeExample = "def next(): T = ...\n        |next     // is expanded to next()"
        i"Previously an empty argument list () was implicitly inserted when calling a nullary method without arguments. E.g.\n        |\n        |{codeExample}\n        |\n        |In Dotty, this idiom is an error. The application syntax has to follow exactly the parameter syntax.\n        |Excluded from this rule are methods that are defined in Java or that override methods defined in Java."

    override open def actions(using Context) =
        List:
            CodeAction(
                title = "Insert ()",
                description = `None`,
                patches = List(ActionPatch(SourcePosition(tree.source, tree.span.endPos), "()"))
            )

open class DuplicateNamedTypeParameter(name: Name)(using Context) extends SyntaxMsg(DuplicateNamedTypeParameterID):
    open def msg(using Context) = i"Type parameter {name} was defined multiple times."
    open def explain(using Context) = ""

open class UndefinedNamedTypeParameter(undefinedName: Name, definedNames: List[Name])(using Context) extends SyntaxMsg(UndefinedNamedTypeParameterID):
    open def msg(using Context) =
        i"Type parameter {undefinedName} is undefined. Expected one of {definedNames.map(_.show).mkString(", ")}."

    open def explain(using Context) = ""

open class IllegalStartOfStatement(what: String, isModifier: Boolean, isStat: Boolean)(using Context) extends SyntaxMsg(IllegalStartOfStatementID):
    open def msg(using Context) =
        if isStat: "this kind of statement is not allowed here"
        else:
            addendum = if isModifier: ": this modifier is not allowed here" else: ""
            s"Illegal start of {what}{addendum}"

    open def explain(using Context) =
        i"A statement is an import or export, a definition or an expression.\n        |Some statements are only allowed in certain contexts"

open class TraitIsExpected(symbol: Symbol)(using Context) extends SyntaxMsg(TraitIsExpectedID):
    open def msg(using Context) = i"{symbol} is not a trait"

    open def explain(using Context) =
        errorCodeExample =
            "class A\n        |class B\n        |\n        |val a = new A with B // will fail with a compile error - class B is not a trait".stripMargin

        codeExample =
            "class A\n        |trait B\n        |\n        |val a = new A with B // compiles normally".stripMargin

        i"Only traits can be mixed into classes using a {hl("with")} keyword.\n        |Consider the following example:\n        |\n        |{errorCodeExample}\n        |\n        |The example mentioned above would fail because B is not a trait.\n        |But if you make B a trait it will be compiled without any errors:\n        |\n        |{codeExample}\n        |"

open class AlreadyDefined(name: Name, owner: Symbol, conflicting: Symbol, addingCaptureSet: Boolean = False)(using Context) extends NamingMsg(AlreadyDefinedID):
    private def isCaptureConflict =
        addingCaptureSet or Feature.ccEnabled and conflicting.isDummyCaptureParam

    open def msg(using Context) =
        def where: String =
            if conflicting.effectiveOwner.`is`(Package) and conflicting.associatedFile != None:
                i" in {conflicting.associatedFile}"
            else if conflicting.owner == owner: ""
            else: i" in {conflicting.owner}"

        def print(tpe: Type): String =
            def addParams(tpe: Type): List[String] =
                match tpe:
                case (tpe: MethodType):
                    s = if tpe.isContextualMethod: i"({tpe.paramInfos}%, %) =>" else: ""
                    s :: addParams(tpe.resType)
                case (tpe: PolyType): i"[{tpe.paramNames}%, %] =>" :: addParams(tpe.resType)
                case tpe: i"{tpe}" :: Nil

            addParams(tpe).mkString(" ")

        def note =
            if conflicting.`is`(Given) and name.startsWith("given_"):
                i"|\n            |\n            |Provide an explicit, unique name to given definitions,\n            |since the names assigned to anonymous givens may clash. For example:\n            |\n            |      given myGiven: {print(atPhase(typerPhase)(conflicting.info))}  // define an instance\n            |      given myGiven @ {print(atPhase(typerPhase)(conflicting.info))} // as a pattern variable\n            |"
            else if owner.`is`(Method) or conflicting.`is`(Method):
                "\n\nNote that overloaded methods must all be defined in the same group of toplevel definitions"
            else: ""

        def defaultMsg =
            if conflicting.isTerm != name.isTermName:
                i"{name} clashes with {conflicting}{where}; the two must be defined together"
            else: i"{name} is already defined as {conflicting}{where}{note}"

        if addingCaptureSet:
            captureKind =
                if not owner.isClass: "capture-set parameter"
                else:
                    typeSym = owner.unforcedDecls.lookup(name.toTypeName)
                    if typeSym.`is`(Param): "capture-set parameter" else: "capture-set member"

            what =
                if conflicting.`is`(Param): "term parameter"
                else if conflicting.owner.isClass: i"member {conflicting}"
                else: "term"

            i"{captureKind} {name} clashes with {what} of the same name"
        else if Feature.ccEnabled and conflicting.isDummyCaptureParam:
            i"{name} clashes with capture-set parameter of the same name"
        else: defaultMsg

    open def explain(using Context) =
        if isCaptureConflict:
            i"Capture-set parameters (declared with ^) range over capture sets. Since both\n         |capture-set parameter names and regular term names can appear in a capture set,\n         |they must be distinct to avoid ambiguity."
        else: ""

open class PackageNameAlreadyDefined(pkg: Symbol)(using Context) extends NamingMsg(PackageNameAlreadyDefinedID):
    open def msg(using Context) =
        def where = if pkg.associatedFile == None: "" else: s" in {pkg.associatedFile}"
        i"{pkg.name} is the name of {pkg}{where}.\n        |It cannot be used at the same time as the name of a package."

    open def explain(using Context) =
        def `or` = if pkg.associatedFile == None: "" else: " or delete the containing class file"
        i"An {hl("object")} or other toplevel definition cannot have the same name as an existing {hl("package")}.\n        |Rename either one of them{`or`}."

open class UnapplyInvalidNumberOfArguments(qual: untpd.Tree, argTypes: List[Type])(using Context) extends SyntaxMsg(UnapplyInvalidNumberOfArgumentsID):
    open def msg(using Context) =
        i"Wrong number of argument patterns for {qual}; expected: ({argTypes}%, %)"

    open def explain(using Context) =
        i"The Unapply method of {qual} was used with incorrect number of arguments.\n        |Expected usage would be something like:\n        |case {qual}({argTypes.map(_ => c'_')}%, %) => ...\n        |\n        |where subsequent arguments would have following types: ({argTypes}%, %).\n        |"

open class UnapplyInvalidReturnType(unapplyResult: Type, unapplyName: Name)(using Context) extends DeclarationMsg(UnapplyInvalidReturnTypeID):
    open def msg(using Context) =
        addendum =
            if Feature.migrateTo3 and unapplyName == nme.unapplySeq:
                "\nYou might want to try to rewrite the extractor to use `unapply` instead."
            else: ""

        i"| {Red(i"{unapplyResult}")} is not a valid result type of an {unapplyName} method of an {Magenta("extractor")}.{addendum}"

    open def explain(using Context) =
        if (unapplyName.show == "unapply"):
            i"\n        |To be used as an extractor, an unapply method has to return a type that either:\n        | - has members {Magenta("isEmpty: Boolean")} and {Magenta("get: S")} (usually an {Green("Option[S]")})\n        | - is a {Green("Boolean")}\n        | - is a {Green("Product")} (like a {Magenta("Tuple2[T1, T2]")}) of arity i with i >= 1, and has members _1 to _i\n        |\n        |See: https://docs.scala-lang.org/scala3/reference/changed-features/pattern-matching.html#fixed-arity-extractors\n        |\n        |Examples:\n        |\n        |class A(val i: Int)\n        |\n        |object B {{\n        |  def unapply(a: A): {Green("Option[Int]")} = Some(a.i)\n        |}}\n        |\n        |object C {{\n        |  def unapply(a: A): {Green("Boolean")} = a.i == 2\n        |}}\n        |\n        |object D {{\n        |  def unapply(a: A): {Green("(Int, Int)")} = (a.i, a.i)\n        |}}\n        |\n        |object Test {{\n        |  def test(a: A) = a match {{\n        |    {Magenta("case B(1)")} => 1\n        |    {Magenta("case a @ C()")} => 2\n        |    {Magenta("case D(3, 3)")} => 3\n        |  }}\n        |}}\n      "
        else:
            i"\n        |To be used as an extractor, an unapplySeq method has to return a type which has members\n        |{Magenta("isEmpty: Boolean")} and {Magenta("get: S")} where {Magenta("S <: Seq[V]")} (usually an {Green("Option[Seq[V]]")}):\n        |\n        |object CharList {{\n        |  def unapplySeq(s: String): {Green("Option[Seq[Char]")} = Some(s.toList)\n        |\n        |  \"example\" match {{\n        |    {Magenta("case CharList(c1, c2, c3, c4, _, _, _)")} =>\n        |      println(s\"$c1,$c2,$c3,$c4\")\n        |    case _ =>\n        |      println(\"Expected *exactly* 7 characters!\")\n        |  }}\n        |}}\n      "

open class StaticFieldsOnlyAllowedInObjects(member: Symbol)(using Context) extends SyntaxMsg(StaticFieldsOnlyAllowedInObjectsID):
    open def msg(using Context) =
        i"{hl("@static")} {member} in {member.owner} must be defined inside a static {hl("object")}."

    open def explain(using Context) = i"{hl("@static")} members are only allowed inside objects."

open class StaticFieldsShouldPrecedeNonStatic(member: Symbol, defns: List[tpd.Tree])(using Context) extends SyntaxMsg(StaticFieldsShouldPrecedeNonStaticID):
    open def msg(using Context) =
        i"{hl("@static")} {member} in {member.owner} must be defined before non-static fields."

    open def explain(using Context) =
        nonStatics = defns.takeWhile(_.symbol != member).take(3).filter(_.isInstanceOf[tpd.ValDef])

        codeExample =
            s"object {member.owner.name.firstPart} {{\n                      |  @static {member} = ...\n                      |  {nonStatics.map(m => s"{m.symbol} = ...").mkString("\n  ")}\n                      |  ...\n                      |}}"

        i"The fields annotated with @static should precede any non @static fields.\n      |This ensures that we do not introduce surprises for users in initialization order of this class.\n      |Static field are initialized when class loading the code of Foo.\n      |Non static fields are only initialized the first  time that Foo is accessed.\n      |\n      |The definition of {member.name} should have been before the non {hl("@static val")}s:\n      |{codeExample}\n      |"

open class CyclicInheritance(symbol: Symbol, addendum: => String)(using Context) extends SyntaxMsg(CyclicInheritanceID):
    open def msg(using Context) = i"Cyclic inheritance: {symbol} extends itself{addendum}"

    open def explain(using Context) =
        codeExample = "class A extends A"
        i"Cyclic inheritance is prohibited in Dotty.\n        |Consider the following example:\n        |\n        |{codeExample}\n        |\n        |The example mentioned above would fail because this type of inheritance hierarchy\n        |creates a \"cycle\" where a not yet defined class A extends itself which makes\n        |impossible to instantiate an object of this class"

open class BadSymbolicReference(denot: SymDenotation)(using Context) extends ReferenceMsg(BadSymbolicReferenceID):
    open def msg(using Context) =
        denotationOwner = denot.owner
        denotationName = ctx.fresh.setSetting(ctx.settings.YdebugNames, True).printer.nameString(denot.name)
        file = denot.symbol.associatedFile
        val (location, src) = if (file != None): (s" in {file}", file.toString) else: ("", "the signature")
        i"Bad symbolic reference. A signature{location}\n        |refers to {denotationName} in {denotationOwner.showKind} {denotationOwner.showFullName} which is not available.\n        |It may be completely missing from the current classpath, or the version on\n        |the classpath might be incompatible with the version used when compiling {src}."

    open def explain(using Context) = ""

open class UnableToExtendSealedClass(pclazz: Symbol)(using Context) extends SyntaxMsg(UnableToExtendSealedClassID):
    open def msg(using Context) = i"Cannot extend {hl("sealed")} {pclazz} in a different source file"

    open def explain(using Context) =
        "A sealed class or trait can only be extended in the same file as its declaration"

open class SymbolHasUnparsableVersionNumber(symbol: Symbol, errorMessage: String)(using Context) extends SyntaxMsg(SymbolHasUnparsableVersionNumberID):
    open def msg(using Context) =
        i"{symbol.showLocated} has an unparsable version number: {errorMessage}"

    open def explain(using Context) =
        i"The {symbol.showLocated} is marked with {hl("@migration")} indicating it has changed semantics\n        |between versions and the {hl("-Xmigration")} settings is used to warn about constructs\n        |whose behavior may have changed since version change."

open class SymbolChangedSemanticsInVersion(symbol: Symbol, migrationVersion: ScalaVersion, migrationMessage: String)(using Context) extends SyntaxMsg(SymbolChangedSemanticsInVersionID):
    open def msg(using Context) =
        i"{symbol.showLocated} has changed semantics in version {migrationVersion}: {migrationMessage}"

    open def explain(using Context) =
        i"The {symbol.showLocated} is marked with {hl("@migration")} indicating it has changed semantics\n        |between versions and the {hl("-Xmigration")} settings is used to warn about constructs\n        |whose behavior may have changed since version change."

open class UnableToEmitSwitch()(using Context) extends SyntaxMsg(UnableToEmitSwitchID):
    open def msg(using Context) = i"Could not emit switch for {hl("@switch")} annotated match"

    open def explain(using Context) =
        codeExample =
            "val ConstantB = 'B'\n        |final val ConstantC = 'C'\n        |def tokenMe(ch: Char) = (ch: @switch) match {\n        |  case '\\t' | '\\n' => 1\n        |  case 'A'         => 2\n        |  case ConstantB   => 3  // a non-literal may prevent switch generation: this would not compile\n        |  case ConstantC   => 4  // a constant value is allowed\n        |  case _           => 5\n        |}".stripMargin

        i"If annotated with {hl("@switch")}, the compiler will verify that the match has been compiled to a\n        |tableswitch or lookupswitch and issue an error if it instead compiles into a series of conditional\n        |expressions. Example usage:\n        |\n        |{codeExample}\n        |\n        |The compiler will not apply the optimisation if:\n        |- the matched value is not of type {hl("Int")}, {hl("Byte")}, {hl("Short")} or {hl("Char")}\n        |- the matched value is not a constant literal\n        |- there are less than three cases"

open class MissingCompanionForStatic(member: Symbol)(using Context) extends SyntaxMsg(MissingCompanionForStaticID):
    open def msg(using Context) = i"{member.owner} does not have a companion class"

    open def explain(using Context) =
        i"An object that contains {hl("@static")} members must have a companion class."

open class PolymorphicMethodMissingTypeInParent(rsym: Symbol, parentSym: Symbol)(using Context) extends SyntaxMsg(PolymorphicMethodMissingTypeInParentID):
    open def msg(using Context) =
        i"Polymorphic refinement {rsym} without matching type in parent {parentSym} is no longer allowed"

    open def explain(using Context) =
        i"Polymorphic {rsym} is not allowed in the structural refinement of {parentSym} because\n        |{rsym} does not override any method in {parentSym}. Structural refinement does not allow for\n        |polymorphic methods."

open class ParamsNoInline(owner: Symbol)(using Context) extends SyntaxMsg(ParamsNoInlineID):
    open def msg(using Context) =
        i"{hl("inline")} modifier can only be used for parameters of inline methods"

    open def explain(using Context) = ""

open class SymbolIsNotAValue(symbol: Symbol)(using Context) extends TypeMsg(SymbolIsNotAValueID):
    open def msg(using Context) =
        kind = if symbol.`is`(Package): i"{symbol}" else: i"Java defined {hl("class " + symbol.name)}"
        s"{kind} is not a value"

    open def explain(using Context) = ""

open class DoubleDefinition(decl: Symbol, previousDecl: Symbol, base: Symbol)(using Context) extends NamingMsg(DoubleDefinitionID):
    from .Signature.MatchDegree import *

    private def erasedType: Type =
        if ctx.erasedTypes: decl.info else: TypeErasure.transformInfo(decl, decl.info)

    open def msg(using Context) =
        def nameAnd = if (decl.name != previousDecl.name): " name and" else: ""

        def details(using Context): String =
            if (decl.isRealMethod and previousDecl.isRealMethod):
                # compare the signatures when both symbols represent methods
                match decl.signature.matchDegree(previousDecl.signature):
                case NoMatch:
                    # If the signatures don't match at all at the current phase, then
                    # they might match after erasure.
                    if ctx.phase.id <= elimErasedValueTypePhase.id: atPhase(elimErasedValueTypePhase.next)(details)
                    else: ""
                    # shouldn't be reachable
                case ParamMatch: "have matching parameter types."
                case MethodNotAMethodMatch: "neither has parameters."
                case FullMatch:
                    hint =
                        if not decl.hasAnnotation(defn.TargetNameAnnot) and not previousDecl.hasAnnotation(defn.TargetNameAnnot):
                            i"\n                    |\n                    |Consider adding a @targetName annotation to one of the conflicting definitions\n                    |for disambiguation."
                        else: ""

                    i"have the same{nameAnd} type {erasedType} after erasure.{hint}"
            else if decl.`is`(CaseAccessor) or previousDecl.`is`(CaseAccessor):
                selector = "_(\\d+)".r
                match decl.name.toString:
                case selector(n): s"{decl.name} is a case element selector and must name the {n}th element"
                case _: ""
            else: ""

        def symLocation(sym: Symbol) =
            lineDesc =
                if (sym.span.exists and sym.span != sym.owner.span): s" at line {sym.srcPos.line + 1}" else: ""

            i"in {sym.owner}{lineDesc}"

        clashDescription =
            if (decl.owner `eq` previousDecl.owner): "Conflicting definitions"
            else if ((decl.owner `eq` base) or (previousDecl `eq` base)):
                "Name clash between defined and inherited member"
            else: "Name clash between inherited members"

        atPhase(typerPhase)(i"{clashDescription}:\n          |{previousDecl.showDcl} {symLocation(previousDecl)} and\n          |{decl.showDcl} {symLocation(decl)}\n          |") + details

    open def explain(using Context) =
        def givenAddendum =
            def isGivenName(sym: Symbol) = sym.name.startsWith("given_")  # Desugar.inventGivenName

            def print(tpe: Type): String =
                def addParams(tpe: Type): List[String] =
                    match tpe:
                    case (tpe: MethodType):
                        s = if tpe.isContextualMethod: i"({tpe.paramInfos}%, %) =>" else: ""
                        s :: addParams(tpe.resType)
                    case (tpe: PolyType): i"[{tpe.paramNames}%, %] =>" :: addParams(tpe.resType)
                    case tpe: i"{tpe}" :: Nil

                addParams(tpe).mkString(" ")

            if decl.`is`(Given) and previousDecl.`is`(Given) and isGivenName(decl) and isGivenName(previousDecl):
                i"| Provide an explicit, unique name to given definitions,\n            |   since the names assigned to anonymous givens may clash. For example:\n            |\n            |      given myGiven: {print(atPhase(typerPhase)(decl.info))}\n            |"
            else: ""

        match decl.signature.matchDegree(previousDecl.signature):
        case FullMatch:
            i"\n        |As part of the Scala compilation pipeline every type is reduced to its erased\n        |(runtime) form. In this phase, among other transformations, generic parameters\n        |disappear and separate parameter-list boundaries are flattened.\n        |\n        |For example, both `f[T](x: T)(y: String): Unit` and `f(x: Any, z: String): Unit`\n        |erase to the same runtime signature `f(x: Object, y: String): Unit`. Note that\n        |parameter names are irrelevant.\n        |\n        |In your code the two declarations\n        |\n        |  {atPhase[String](typerPhase)(previousDecl.showDcl)}\n        |  {atPhase[String](typerPhase)(decl.showDcl)}\n        |\n        |erase to the identical signature\n        |\n        |  {erasedType}\n        |\n        |so the compiler cannot keep both: the generated bytecode symbols would collide.\n        |\n        |To fix this error, you must disambiguate the two definitions by doing one of the following:\n        |\n        |1. Rename one of the definitions.{givenAddendum}\n        |2. Keep the same names in source but give one definition a distinct\n        |   bytecode-level name via `@targetName`; for example:\n        |\n        |      @targetName(\"{decl.name.show}_2\")\n        |      {atPhase[String](typerPhase)(decl.showDcl)}\n        |\n        |Choose the `@targetName` argument carefully: it is the name that will be used\n        |when calling the method externally, so it should be unique and descriptive.\n        |"
        case _: ""
end DoubleDefinition

open class ImportedTwice(sel: Name)(using Context) extends SyntaxMsg(ImportedTwiceID):
    open def msg(using Context) = s"{sel.show} is imported twice on the same import line."
    open def explain(using Context) = ""

open class UnimportedAndImported(sel: Name, isImport: Boolean)(using Context) extends SyntaxMsg(UnimportedAndImportedID):
    open def msg(using Context) =
        otherStr = if isImport: "and imported" else: "twice"
        s"{sel.show} is unimported {otherStr} on the same import line."

    open def explain(using Context) = ""

open class TypeTestAlwaysDiverges(scrutTp: Type, testTp: Type)(using Context) extends SyntaxMsg(TypeTestAlwaysDivergesID):
    open def msg(using Context) =
        s"This type test will never return a result since the scrutinee type {scrutTp.show} does not contain any value."

    open def explain(using Context) = ""

# Relative of CyclicReferenceInvolvingImplicit and RecursiveValueNeedsResultType
open class TermMemberNeedsResultTypeForImplicitSearch(open val ex: CyclicReference)(using Context) extends CyclicMsg(TermMemberNeedsNeedsResultTypeForImplicitSearchID):
    open def msg(using Context) =
        i"{cycleSym} needs result type because its right-hand side attempts implicit search{context}"

    open def explain(using Context) =
        i"|The right hand-side of {cycleSym}'s definition requires an implicit search at the highlighted position.\n        |To avoid this error, give `{cycleSym}` an explicit type.\n        |"

open class ClassCannotExtendEnum(cls: Symbol, parent: Symbol)(using Context) extends SyntaxMsg(ClassCannotExtendEnumID):
    open def msg(using Context) =
        i"{cls} in {cls.owner} extends enum {parent.name}, but extending enums is prohibited."

    open def explain(using Context) = ""

open class NotAnExtractor(tree: untpd.Tree)(using Context) extends PatternMatchMsg(NotAnExtractorID):
    open def msg(using Context) =
        i"{tree} cannot be used as an extractor in a pattern because it lacks an {hl("unapply")} or {hl("unapplySeq")} method with the appropriate signature"

    open def explain(using Context) =
        i"|An {hl("unapply")} method should be in an {hl("object")}, take a single explicit term parameter, and:\n        |  - If it is just a test, return a {hl("Boolean")}. For example {hl("case even()")}\n        |  - If it returns a single sub-value of type T, return an {hl("Option[T]")}\n        |  - If it returns several sub-values T1,...,Tn, group them in an optional tuple {hl("Option[(T1,...,Tn)]")}\n        |\n        |Additionaly, {hl("unapply")} or {hl("unapplySeq")} methods cannot take type parameters after their explicit term parameter.\n        |\n        |Sometimes, the number of sub-values isn't fixed and we would like to return a sequence.\n        |For this reason, you can also define patterns through {hl("unapplySeq")} which returns {hl("Option[Seq[T]]")}.\n        |This mechanism is used for instance in pattern {hl("case List(x1, ..., xn)")}"

open class ExtractorNotFound(open val name: Name)(using Context) extends NotFoundMsg(ExtractorNotFoundID):
    open def msg(using Context) = i"no pattern match extractor named {name} was found"

    open def explain(using Context) =
        i"An application {name}(...) in a pattern can refer to an extractor\n       |which defines an unapply or unapplySeq method. Example:\n       |\n       |  object split:\n       |    def unapply(x: String) =\n       |      val (leading, trailing) = x.splitAt(x.length / 2)\n       |      Some((leading, trailing))\n       |\n       |  val split(fst, snd) = \"HiHo\"\n       |\n       |The extractor pattern `split(fst, snd)` defines `fst` as the first half \"Hi\" and\n       |`snd` as the second half \"Ho\" of the right hand side \"HiHo\". Case classes and\n       |enum cases implicitly define extractors with the name of the class or enum case.\n       |Here, no extractor named {name} was found, so the pattern could not be typed."

open class MemberWithSameNameAsStatic()(using Context) extends SyntaxMsg(MemberWithSameNameAsStaticID):
    open def msg(using Context) =
        i"Companion classes cannot define members with same name as a {hl("@static")} member"

    open def explain(using Context) = ""

open class PureExpressionInStatementPosition(stat: untpd.Tree, open val exprOwner: Symbol)(using Context) extends Message(PureExpressionInStatementPositionID):
    open def kind = MessageKind.PotentialIssue
    open def msg(using Context) = "A pure expression does nothing in statement position"

    open def explain(using Context) =
        i"The pure expression {stat} doesn't have any side effect and its result is not assigned elsewhere.\n        |It can be removed without changing the semantics of the program. This may indicate an error."

open class PureUnitExpression(stat: untpd.Tree, tpe: Type)(using Context) extends Message(PureUnitExpressionID):
    open def kind = MessageKind.PotentialIssue

    open def msg(using Context) =
        i"Discarded non-Unit value of type {tpe.widen}. Add `: Unit` to discard silently."

    open def explain(using Context) =
        i"As this expression is not of type Unit, it is desugared into `{{ {stat}; () }}`.\n       |Here the `{stat}` expression is a pure statement that can be discarded.\n       |Therefore the expression is effectively equivalent to `()`."

open class UnqualifiedCallToAnyRefMethod(stat: untpd.Tree, method: Symbol)(using Context) extends Message(UnqualifiedCallToAnyRefMethodID):
    open def kind = MessageKind.PotentialIssue

    open def msg(using Context) =
        i"Universal method {hl(method.name.toString)} does not resolve to the enclosing class"

    open def explain(using Context) =
        getClassExtraHint =
            if method.name == nme.getClass_ and ctx.settings.classpath.value.contains("scala3-staging"):
                i"\n\n\n           |This class should not be used to get the classloader for `scala.quoted.staging.Compile.make`."
            else: ""

        i"Top-level unqualified calls to {hl("AnyRef")} or {hl("Any")} methods such as {hl(method.name.toString)} are\n       |resolved to calls on {hl("Predef")} or on imported methods. This might not be what\n       |you intended.{getClassExtraHint}"

open class SynchronizedCallOnValueClass(stat: tpd.Tree)(using Context) extends Message(SynchronizedCallOnValueClassID):
    open def kind = MessageKind.PotentialIssue
    open def msg(using Context) = i"Suspicious {hl("synchronized")} call on value class"

    open def explain(using Context) =
        i"|You called the {hl("synchronized")} method on a value class. This might not be what\n        |you intended."

open class ExtensionNullifiedByMember(method: Symbol, target: Symbol)(using Context) extends Message(ExtensionNullifiedByMemberID):
    open def kind = MessageKind.PotentialIssue

    open def msg(using Context) =
        targetName = hl(target.name.toString)
        i"Extension method {hl(method.name.toString)} will never be selected from type {targetName}\n       |because {targetName} already has a member with the same name and compatible parameter types."

    open def explain(using Context) =
        i"Although extensions can be overloaded, they do not overload existing member methods.\n       |An extension method can be invoked as a regular method, but if that is the intended usage,\n       |it should not be defined as an extension.\n       |\n       |The extension may be invoked as though selected from an arbitrary type if conversions are in play."

open class ExtensionHasDefault(method: Symbol)(using Context) extends Message(ExtensionHasDefaultID):
    open def kind = MessageKind.PotentialIssue

    open def msg(using Context) =
        i"Extension method {hl(method.name.toString)} should not have a default argument for its receiver."

    open def explain(using Context) =
        i"The receiver cannot be omitted when an extension method is invoked as a selection.\n       |A default argument for that parameter would never be used in that case.\n       |An extension method can be invoked as a regular method, but if that is the intended usage,\n       |it should not be defined as an extension."

open class TraitCompanionWithMutableStatic()(using Context) extends SyntaxMsg(TraitCompanionWithMutableStaticID):
    open def msg(using Context) = i"Companion of traits cannot define mutable @static fields"
    open def explain(using Context) = ""

open class LazyStaticField()(using Context) extends SyntaxMsg(LazyStaticFieldID):
    open def msg(using Context) = i"Lazy @static fields are not supported"
    open def explain(using Context) = ""

open class StaticOverridingNonStaticMembers()(using Context) extends SyntaxMsg(StaticOverridingNonStaticMembersID):
    open def msg(using Context) =
        i"{hl("@static")} members cannot override or implement non-static ones"

    open def explain(using Context) = ""

open class OverloadInRefinement(rsym: Symbol)(using Context) extends DeclarationMsg(OverloadInRefinementID):
    open def msg(using Context) = "Refinements cannot introduce overloaded definitions"

    open def explain(using Context) =
        i"The refinement `{rsym}` introduces an overloaded definition.\n        |Refinements cannot contain overloaded definitions."

open class NoMatchingOverload(open val alternatives: List[SingleDenotation], pt: Type)(using Context) extends TypeMsg(NoMatchingOverloadID):
    open def msg(using Context) =
        i"None of the {err.overloadedAltsStr(alternatives)}\n        |match {err.expectedTypeStr(pt)}"

    open def explain(using Context) = ""

open class StableIdentPattern(tree: untpd.Tree, pt: Type)(using Context) extends TypeMsg(StableIdentPatternID):
    open def msg(using Context) = i"Stable identifier required, but {tree} found"
    open def explain(using Context) = ""

open class IllegalSuperAccessor(base: Symbol, memberName: Name, targetName: Name, acc: Symbol, accTp: Type, other: Symbol, otherTp: Type)(using Context) extends DeclarationMsg(IllegalSuperAccessorID):
    open def msg(using Context) =
        # The mixin containing a super-call that requires a super-accessor
        accMixin = acc.owner
        # The class or trait that the super-accessor should resolve too in `base`
        otherMixin = other.owner
        # The super-call in `accMixin`
        superCall = hl(i"super.{memberName}")
        # The super-call that the super-accesors in `base` forwards to
        resolvedSuperCall = hl(i"super[{otherMixin.name}].{memberName}")

        # The super-call that we would have called if `super` in traits behaved like it
        # does in classes, i.e. followed the linearization of the trait itself.
        staticSuperCall =
            staticSuper =
                accMixin.asClass.info.parents.reverse.find:
                    _.nonPrivateMember(memberName).matchingDenotation(accMixin.thisType, acc.info, targetName).exists

            staticSuperName =
                match staticSuper:
                case Some(parent): parent.classSymbol.name.show
                case `None`: #[ Might be reachable under separate compilation ]# "SomeParent"

            hl(i"super[{staticSuperName}].{memberName}")

        i"{base} cannot be defined due to a conflict between its parents when\n       |implementing a super-accessor for {memberName} in {accMixin}:\n       |\n       |1. One of its parent ({accMixin.name}) contains a call {superCall} in its body,\n       |   and when a super-call in a trait is written without an explicit parent\n       |   listed in brackets, it is implemented by a generated super-accessor in\n       |   the class that extends this trait based on the linearization order of\n       |   the class.\n       |2. Because {otherMixin.name} comes before {accMixin.name} in the linearization\n       |   order of {base.name}, and because {otherMixin.name} overrides {memberName},\n       |   the super-accessor in {base.name} is implemented as a call to\n       |   {resolvedSuperCall}.\n       |3. However,\n       |   {otherTp.widenExpr} (the type of {resolvedSuperCall} in {base.name})\n       |   is not a subtype of\n       |   {accTp.widenExpr} (the type of {memberName} in {accMixin}).\n       |   Hence, the super-accessor that needs to be generated in {base.name}\n       |   is illegal.\n       |\n       |Here are two possible ways to resolve this:\n       |\n       |1. Change the linearization order of {base.name} such that\n       |   {accMixin.name} comes before {otherMixin.name}.\n       |2. Alternatively, replace {superCall} in the body of {accMixin} by a\n       |   super-call to a specific parent, e.g. {staticSuperCall}\n       |"

    open def explain(using Context) = ""

open class TraitParameterUsedAsParentPrefix(cls: Symbol)(using Context) extends DeclarationMsg(TraitParameterUsedAsParentPrefixID):
    open def msg(using Context) =
        s"{cls.show} cannot extend from a parent that is derived via its own parameters"

    open def explain(using Context) =
        i"\n       |The parent class/trait that {cls.show} extends from is obtained from\n       |the parameter of {cls.show}. This is disallowed in order to prevent\n       |outer-related Null Pointer Exceptions in Scala.\n       |\n       |In order to fix this issue consider directly extending from the parent rather\n       |than obtaining it from the parameters of {cls.show}.\n       |"

open class UnknownNamedEnclosingClassOrObject(name: TypeName)(using Context) extends ReferenceMsg(UnknownNamedEnclosingClassOrObjectID):
    open def msg(using Context) = i"no enclosing class or object is named '{hl(name.show)}'"

    open def explain(using Context) =
        i"\n    |The class or object named '{hl(name.show)}' was used as a visibility\n    |modifier, but could not be resolved. Make sure that\n    |'{hl(name.show)}' is not misspelled and has been imported into the\n    |current scope.\n    "

open class IllegalCyclicTypeReference(open val ex: CyclicReference, sym: Symbol, where: String, lastChecked: Type)(using Context) extends CyclicMsg(IllegalCyclicTypeReferenceID):
    open def msg(using Context) =
        lastCheckedStr =
            try: lastChecked.show
            except CyclicReference as ex: "..."

        i"illegal cyclic type reference: {where} {hl(lastCheckedStr)} of {sym} refers back to the type itself{context}"

    open def explain(using Context) = ""

open class ErasedTypesCanOnlyBeFunctionTypes()(using Context) extends SyntaxMsg(ErasedTypesCanOnlyBeFunctionTypesID):
    open def msg(using Context) =
        "Types with erased keyword can only be function types `(erased x: T ...) => ...`"

    open def explain(using Context) = ""

open class CaseClassMissingNonImplicitParamList(cdef: untpd.TypeDef)(using Context) extends SyntaxMsg(CaseClassMissingNonImplicitParamListID):
    open def msg(using Context) =
        i"|A {hl("case class")} must have at least one leading non-implicit parameter list"

    open def explain(using Context) =
        i"|{cdef.name} must have at least one leading non-implicit parameter list,\n        | if you're aiming to have a case class parametrized only by implicit ones, you should\n        | add an explicit {hl("()")} as the first parameter list to {cdef.name}."

open class EnumerationsShouldNotBeEmpty(cdef: untpd.TypeDef)(using Context) extends SyntaxMsg(EnumerationsShouldNotBeEmptyID):
    open def msg(using Context) = "Enumerations must contain at least one case"

    open def explain(using Context) =
        i"|Enumeration {cdef.name} must contain at least one case\n        |Example Usage:\n        | {hl("enum")} {cdef.name} {{\n        |    {hl("case")} Option1, Option2\n        | }}\n        |"

open class TypedCaseDoesNotExplicitlyExtendTypedEnum(enumDef: Symbol, caseDef: untpd.TypeDef)(using Context) extends SyntaxMsg(TypedCaseDoesNotExplicitlyExtendTypedEnumID):
    open def msg(using Context) =
        i"explicit extends clause needed because both enum case and enum class have type parameters"

    open def explain(using Context) =
        i"Enumerations where the enum class as well as the enum case have type parameters need\n        |an explicit extends.\n        |for example:\n        | {hl("enum")} {enumDef.name}[T] {{\n        |  {hl("case")} {caseDef.name}[U](u: U) {hl("extends")} {enumDef.name}[U]\n        | }}\n        |"

open class IllegalRedefinitionOfStandardKind(kindType: String, name: Name)(using Context) extends SyntaxMsg(IllegalRedefinitionOfStandardKindID):
    open def msg(using Context) = i"illegal redefinition of standard {kindType} {name}"

    open def explain(using Context) =
        i"| \"{name}\" is a standard Scala core `{kindType}`\n        | Please choose a different name to avoid conflicts\n        |"

open class ExtensionCanOnlyHaveDefs(mdef: untpd.Tree)(using Context) extends SyntaxMsg(ExtensionCanOnlyHaveDefsID):
    open def msg(using Context) = i"Only methods allowed here, since collective parameters are given"

    open def explain(using Context) =
        i"Extension clauses can only have `def`s\n        | `{mdef.show}` is not a valid expression here.\n        |"

open class UnexpectedPatternForSummonFrom(tree: Tree[?])(using Context) extends SyntaxMsg(UnexpectedPatternForSummonFromID):
    open def msg(using Context) =
        i"Unexpected pattern for summonFrom. Expected {hl("`x: T`")} or {hl("`_`")}"

    open def explain(using Context) =
        i"|The pattern \"{tree.show}\" provided in the {hl("case")} expression of the {hl("summonFrom")},\n        | needs to be of the form {hl("`x: T`")} or {hl("`_`")}.\n        |\n        | Example usage:\n        | inline def a = summonFrom {{\n        |  case x: T => ???\n        | }}\n        |\n        | or\n        | inline def a = summonFrom {{\n        |  case _ => ???\n        | }}\n        |"

open class AnonymousInstanceCannotBeEmpty(impl: untpd.Template)(using Context) extends SyntaxMsg(AnonymousInstanceCannotBeEmptyID):
    open def msg(using Context) =
        i"anonymous instance must implement a type or have at least one extension method"

    open def explain(using Context) =
        i"|Anonymous instances cannot be defined with an empty body. The block\n        |`{impl.show}` should either contain an implemented type or at least one extension method.\n        |"

open class ModifierNotAllowedForDefinition(flag: Flag, explanation: => String = "")(using Context) extends SyntaxMsg(ModifierNotAllowedForDefinitionID):
    open def msg(using Context) = i"Modifier {hl(flag.flagsString)} is not allowed for this definition"
    open def explain(using Context) = explanation

open class RedundantModifier(flag: Flag)(using Context) extends SyntaxMsg(RedundantModifierID):
    open def msg(using Context) = i"Modifier {hl(flag.flagsString)} is redundant for this definition"
    open def explain(using Context) = ""

open class InvalidReferenceInImplicitNotFoundAnnotation(typeVar: String, owner: String)(using Context) extends ReferenceMsg(InvalidReferenceInImplicitNotFoundAnnotationID):
    open def msg(using Context) =
        i"|Invalid reference to a type variable {hl(typeVar)} found in the annotation argument.\n                |The variable does not occur as a parameter in the scope of {hl(owner)}.\n                |"

    open def explain(using Context) = ""

open class CaseClassInInlinedCode(tree: tpd.Tree)(using Context) extends SyntaxMsg(CaseClassInInlinedCodeID):
    open def defKind = if tree.symbol.`is`(Module): "object" else: "class"

    open def msg(using Context) =
        s"Case {defKind} definitions are not allowed in inline methods or quoted code. Use a normal {defKind} instead."

    open def explain(using Context) =
        i"Case class/object definitions generate a considerable footprint in code size.\n        |Inlining such definition would multiply this footprint for each call site.\n        |"

open class ImplicitSearchTooLargeWarning(limit: Int, openSearchPairs: List[(Candidate, Type)])(using Context) extends TypeMsg(ImplicitSearchTooLargeID):
    override open def showAlways = True

    open def showQuery(query: (Candidate, Type))(using Context): String =
        i"  {query._1.ref.symbol.showLocated}  for  {query._2}}}"

    open def msg(using Context) =
        i"Implicit search problem too large.\n        |an implicit search was terminated with failure after trying {limit} expressions.\n        |The root candidate for the search was:\n        |\n        |{showQuery(openSearchPairs.last)}\n        |\n        |You can change the behavior by setting the `-Ximplicit-search-limit` value.\n        |Smaller values cause the search to fail faster.\n        |Larger values might make a very large search problem succeed.\n        |"

    open def explain(using Context) =
        i"The overflow happened with the following lists of tried expressions and target types,\n        |starting with the root query:\n        |\n        |{openSearchPairs.reverse.map(showQuery)}%\n%\n      "

open class TargetNameOnTopLevelClass(symbol: Symbol)(using Context) extends SyntaxMsg(TargetNameOnTopLevelClassID):
    open def msg(using Context) = i"{hl("@targetName")} annotation not allowed on top-level {symbol}"

    open def explain(using Context) =
        annot = symbol.getAnnotation(defn.TargetNameAnnot).get
        i"The @targetName annotation may be applied to a top-level {hl("val")} or {hl("def")}, but not\n        |a top-level {hl("class")}, {hl("trait")}, or {hl("object")}.\n        |\n        |This restriction is due to the naming convention of Java classfiles, whose filenames\n        |are based on the name of the class defined within. If @targetName were permitted\n        |here, the name of the classfile would be based on the target name, and the compiler\n        |could not associate that classfile with the Scala-visible defined name of the class.\n        |\n        |If your use case requires @targetName, consider wrapping {symbol} in an {hl("object")}\n        |(and possibly exporting it), as in the following example:\n        |\n        |{hl("object Wrapper:")}\n        |  {annot} {symbol} {{ ... }}\n        |\n        |{hl("export")} Wrapper.{symbol.name}  {hl("// optional")}"

open class NotClassType(tp: Type)(using Context) extends TypeMsg(NotClassTypeID), ShowMatchTrace(tp):
    open def msg(using Context) = i"{tp} is not a class type"

    open def explain(using Context) =
        i"A class type includes classes and traits in a specific order. Defining a class, even an anonymous class,\n        |requires specifying a linearization order for the traits it extends. For example, `A & B` is not a class type\n        |because it doesn't specify which trait takes precedence, A or B. For more information about class types, please see the Scala Language Specification.\n        |Class types also can't have refinements."

open class NotConstant(suffix: String, tp: Type)(using Context) extends TypeMsg(NotConstantID), ShowMatchTrace(tp):
    open def msg(using Context) =
        i"{tp} is not a constant type" + (if suffix.isEmpty: "" else: i"; {suffix}")

    open def explain(using Context) = ""

open class MissingImplicitArgument(arg: tpd.Tree, pt: Type, where: String, paramSymWithMethodCallTree: Option[(Symbol, tpd.Tree)] = `None`, ignoredInstanceNormalImport: => Option[SearchSuccess], ignoredConvertibleImplicits: => Iterable[TermRef])(using Context) extends TypeMsg(MissingImplicitArgumentID), ShowMatchTrace(pt):
    match arg.tpe:
    case (ambi: AmbiguousImplicits): withoutDisambiguation()
    case _: ()

    open def userDefinedErrorString(raw: String, paramNames: List[String], args: List[Type])(using Context): String =
        """ Format `raw` implicitNotFound or implicitAmbiguous argument, replacing
            all occurrences of `${X}` where `X` is in `paramNames` with the
            corresponding shown type in `args`.
        """
        def translate(name: String): Option[String] =
            idx = paramNames.indexOf(name)
            if (idx >= 0): Some(i"{args(idx)}") else: `None`

        "\\$\\{\\s*([^}\\s]+)\\s*\\}".r.replaceAllIn(raw, (x: Regex.Match) =>
            match (x: Regex.Match):
            case Regex.Groups(v: String): quoteReplacement(translate(v).getOrElse("?" + v)).nn
        )

    open def formatAnnotationMessage(rawMsg: String, sym: Symbol, paramNames: List[Name], args: List[Type], substituteType: Type => Type)(using Context): String =
        " @param rawMsg           Message template with variables, e.g. \"Variable A is \\${A}\"\n @param sym              Symbol of the annotated type or of the method whose parameter was annotated\n @param paramNames       Names of type parameters to substitute with `args` in the message template\n @param args             Resolved type arguments to substitute for `paramNames` in the message template\n @param substituteType   Function substituting specific types for abstract types associated with variables, e.g A -> Int"
        substitutableTypesSymbols = substitutableTypeSymbolsInScope(sym)
        userDefinedErrorString(
            rawMsg,
            paramNames = (paramNames ::: substitutableTypesSymbols.map(_.name)).map(_.unexpandedName.toString),
            args = args ::: substitutableTypesSymbols.map(_.typeRef).map(substituteType)
        )

    open def userDefinedMsg(sym: Symbol, cls: Symbol)(using Context) =
        """ Extract a user defined error message from a symbol `sym`
            with an annotation matching the given class symbol `cls`.
        """
        [msg for ann in sym.getAnnotation(cls) for msg in ann.argumentConstantString(0)]

    # Don't inherit "No implicit view available..." message if subtypes of Function1 are not treated as implicit conversions anymore
    open def userDefinedImplicitNotFoundTypeMessageFor(sym: Symbol, params: List[ParamInfo] = Nil, args: List[Type] = Nil)(using Context): Option[String] =
        userDefinedMsg(sym, defn.ImplicitNotFoundAnnot).traverse: rawMsg =>
            if Feature.migrateTo3 or sym != defn.Function1:
                yield:
                    paramNames = params.map(_.paramName)
                    formatAnnotationMessage(rawMsg, sym, paramNames, args, _.asSeenFrom(pt, sym))

    open def userDefinedImplicitNotFoundParamMessage(using Context): Option[String] =
        """ Extracting the message from a method parameter, e.g. in

            trait Foo

            def foo(implicit @annotation.implicitNotFound("Foo is missing") foo: Foo): Any = ???
        """
        paramSymWithMethodCallTree.flatMap: (sym, applTree) =>
            userDefinedMsg(sym, defn.ImplicitNotFoundAnnot).map: rawMsg =>
                fn = tpd.funPart(applTree)
                targs = tpd.typeArgss(applTree).flatten
                methodOwner = fn.symbol.owner
                methodOwnerType = tpd.qualifier(fn).tpe
                methodTypeParams = fn.symbol.paramSymss.flatten.withFilter(_.isType).map(_.name)
                methodTypeArgs = targs.map(_.tpe)
                formatAnnotationMessage(
                    rawMsg,
                    sym.owner,
                    methodTypeParams,
                    methodTypeArgs,
                    _.asSeenFrom(methodOwnerType, methodOwner)
                )

    open def userDefinedImplicitNotFoundTypeMessage(using Context): Option[String] =
        def recur(tp: Type, params: List[ParamInfo] = Nil, args: List[Type] = Nil): Option[String] =
            match tp:
            case (tp: AppliedType):
                tycon = tp.typeConstructor
                typeParams = if tycon.isLambdaSub: tycon.hkTypeParams else: tycon.typeParams
                recur(tycon, typeParams ::: params, tp.args ::: args)
            case (tp: TypeRef):
                userDefinedImplicitNotFoundTypeMessageFor(tp.symbol, params, args).orElse(recur(tp.info))
            case (tp: ClassInfo):
                tp.baseClasses.iterator.map(userDefinedImplicitNotFoundTypeMessageFor(_)).find(_.isDefined).flatten
            case (tp: TypeProxy): recur(tp.superType)
            case (tp: AndType): recur(tp.tp1).orElse(recur(tp.tp2))
            case _: `None`

        recur(pt)

    open def userDefinedImplicitNotFoundMessage(explain: Boolean)(using Context): Option[String] =
        """ The implicitNotFound annotation on the parameter, or else on the type.
            implicitNotFound message strings starting with `explain=` are intended for
            additional explanations, not the message proper. The leading `explain=` is
            dropped in this case.
            @param explain  The message is used for an additional explanation, not
                            the message proper.
        """
        explainTag = "explain="

        def filter(msg: Option[String]) =
            match msg:
            case Some(str):
                if str.startsWith(explainTag): if explain: Some(str.drop(explainTag.length)) else: `None`
                else if explain: `None`
                else: msg
            case `None`: `None`

        filter(userDefinedImplicitNotFoundParamMessage).orElse:
            filter(userDefinedImplicitNotFoundTypeMessage)

    open def noteTrailingContextOfExtension(explain: Boolean)(using Context): Option[String] =
        paramSymWithMethodCallTree.flatMap: (sym, applTree) =>
            def hasLeadingImplicit(tpe: Type): Boolean =
                resTypes = Iterator.iterate(tpe.resultType)(_.resultType)
                val (prefix, suffix) = resTypes.span(_.isContextualMethod)
                tps = prefix ++ suffix.drop(1).takeWhile(_.isContextualMethod)
                tps.exists:
                    case (mt: MethodType): mt.paramNames.contains(sym.name)
                    case (pt: PolyType): False

            if applTree.symbol.`is`(Extension) and sym.info.typeSymbol != defn.SameTypeClass and sym.info.typeSymbol != defn.SubTypeClass and not hasLeadingImplicit(applTree.symbol.info):
                name = if sym.name.`is`(SimpleNameKind): i"`{sym.name}`" else: "The missing arg"
                ext = applTree.symbol.name
                Some:
                    if explain:
                        i"|{name} is not a leading implicit of `{ext}`; it is not used to construct the extension.\n                |Write an explicit `using` clause at the beginning of the extension method to keep it from\n                |being considered for this method application. Context bounds, when desugared, are appended\n                |to the end of the signature even though they are written at the beginning."
                    else: i"\n\nNote: {name} does not affect whether extension `{ext}` is chosen."
            else: `None`

    object AmbiguousImplicitMsg:
        def unapply(search: SearchSuccess): Option[String] =
            userDefinedMsg(search.ref.symbol, defn.ImplicitAmbiguousAnnot)

    open def msg(using Context): String =
        def formatMsg(shortForm: String)(headline: String = shortForm) =
            match arg:
            case (arg: SearchFailureIdent[_]):
                match arg.tpe:
                case (_: NoMatchingImplicits): headline
                case (tpe: SearchFailureType): i"{headline}. {tpe.explanation}"
                case _: headline
            case _:
                match arg.tpe:
                case (tpe: SearchFailureType):
                    original =
                        match arg:
                        case Inlined(call, _, _): call
                        case _: arg

                    i"{headline}.\n              |I found:\n              |\n              |    {original.show.replace("\n", "\n    ")}\n              |\n              |But {tpe.explanation}."
                case _: headline

        def location(preposition: String) = if (where.isEmpty): "" else: s" {preposition} {where}"

        def defaultAmbiguousImplicitMsg(ambi: AmbiguousImplicits) =
            """ Default error message for non-nested ambiguous implicits."""
            s"Ambiguous given instances: {ambi.explanation}{location("of")}{ambi.priorityChangeWarningNote}"

        def defaultImplicitNotFoundMessage =
            """ Default error messages for non-ambiguous implicits, or nested ambiguous
                implicits.

                The default message is shown for ambiguous implicits only if they have
                the `nested` flag set. In this case, we output "no best given instance"
                instead of "no given instance".
            """
            bestStr = if arg.tpe.isInstanceOf[AmbiguousImplicits]: " best" else: ""
            i"No{bestStr} given instance of type {pt} was found{location("for")}"

        def userDefinedAmbiguousImplicitMsg(alt: SearchSuccess, raw: String) =
            """ Construct a custom error message given an ambiguous implicit
                candidate `alt` and a user defined message `raw`.
            """
            params =
                match alt.ref.underlying:
                case (p: PolyType): p.paramNames.map(_.toString)
                case _: Nil

            def resolveTypes(targs: List[tpd.Tree])(using Context) =
                targs.map(a => Inferencing.fullyDefinedType(a.tpe, "type argument", a.srcPos))

            # We can extract type arguments from:
            #   - a function call:
            #     @implicitAmbiguous("msg A=${A}")
            #     implicit def f[A](): String = ...
            #     implicitly[String] // found: f[Any]()
            #
            #   - an eta-expanded function:
            #     @implicitAmbiguous("msg A=${A}")
            #     implicit def f[A](x: Int): String = ...
            #     implicitly[Int => String] // found: x => f[Any](x)

            call = tpd.closureBody(alt.tree)  # the tree itself if not a closure
            targs = tpd.typeArgss(call).flatten
            args = resolveTypes(targs)(using ctx.fresh.setTyperState(alt.tstate))
            userDefinedErrorString(raw, params, args)

        #[* Extracting the message from a type, e.g. in
         *
         *  @annotation.implicitNotFound("Foo is missing")
         *  trait Foo
         *
         *  def foo(implicit foo: Foo): Any = ???
        ]#
        match arg.tpe:
        case (ambi: AmbiguousImplicits) if not ambi.nested:
            match (ambi.alt1, ambi.alt2):
            case (AmbiguousImplicitMsg(msg) as alt, _): userDefinedAmbiguousImplicitMsg(alt, msg)
            case (_, AmbiguousImplicitMsg(msg) as alt): userDefinedAmbiguousImplicitMsg(alt, msg)
            case _: defaultAmbiguousImplicitMsg(ambi)
        case TooUnspecific(target) as ambi:
            i"No implicit search was attempted{location("for")}\n            |since the expected type {target} is not specific enough"
        case _:
            shortMessage =
                userDefinedImplicitNotFoundMessage(explain = False).getOrElse(defaultImplicitNotFoundMessage)

            formatMsg(shortMessage)()
    end msg

    override open def msgPostscript(using Context) =
        match arg.tpe:
        case (_: AmbiguousImplicits): ""  # show no disambiguation
        case (_: TooUnspecific): super.msgPostscript  # show just disambiguation and match type trace
        case _:
            # show all available additional info
            def hiddenImplicitNote(s: SearchSuccess) =
                i"\n\nNote: {s.ref.symbol.showLocated} was not considered because it was not imported with `import given`."

            def showImplicitAndConversions(imp: TermRef, convs: Iterable[TermRef]) =
                i"\n- {imp.symbol.showDcl}{convs.map(c => "\n    - " + c.symbol.showDcl).mkString}"

            def noChainConversionsNote(ignoredConvertibleImplicits: Iterable[TermRef]): Option[String] =
                Option.when(ignoredConvertibleImplicits.nonEmpty):
                    i"\n\nNote: implicit conversions are not automatically applied to arguments of using clauses. " + i"You will have to pass the argument explicitly.\n" + i"The following implicits in scope can be implicitly converted to {pt.show}:" + ignoredConvertibleImplicits.map(imp => s"\n- {imp.symbol.showDcl}").mkString

            def importSuggestionAddendum: String =
                match arg.tpe:
                # If the failure was caused by an underlying NoMatchingImplicits, compute the addendum for its expected type
                case (noMatching: NoMatchingImplicits): #[ FIXME also handle SynthesisFailure ]# ctx.typer.importSuggestionAddendum(noMatching.expectedType)
                case _: ctx.typer.importSuggestionAddendum(pt)

            super.msgPostscript + noteTrailingContextOfExtension(explain = False).getOrElse("") + ignoredInstanceNormalImport.map(hiddenImplicitNote).orElse(noChainConversionsNote(ignoredConvertibleImplicits)).getOrElse(importSuggestionAddendum)

    open def explain(using Context) =
        userDefinedImplicitNotFoundMessage(explain = True).getOrElse("") + noteTrailingContextOfExtension(explain = True).getOrElse("")
end MissingImplicitArgument

open class CannotBeAccessed(tpe: NamedType, superAccess: Boolean)(using Context) extends ReferenceMsg(CannotBeAccessedID):
    open def msg(using Context) =
        pre = tpe.prefix
        name = tpe.name
        alts = tpe.denot.alternatives.map(_.symbol).filter(_.exists)

        whatCanNot =
            match alts:
            case Nil: i"{name} cannot"
            case sym :: Nil: i"{if (sym.owner == pre.typeSymbol): sym.show else: sym.showLocated} cannot"
            case _: i"none of the overloaded alternatives named {name} can"

        where = if (ctx.owner.exists): i" from {ctx.owner.enclosingClass}" else: ""
        whyNot = new StringBuilder
        for alt in alts:
            cls = alt.protectedOwner.enclosingSubClass
            inTrait = alt.`is`(Protected) and cls.exists and alt.isJavaStaticAccessedInTrait(cls)
            owner = if cls.exists and not inTrait: cls else: alt.protectedOwner

            val location: String =
                if alt.`is`(Protected):
                    if alt.privateWithin.exists and alt.privateWithin != owner:
                        if owner.`is`(Final): alt.privateWithin.showLocated
                        else: s"{alt.privateWithin.showLocated}, or {owner.showLocated} or one of its subclasses"
                    else if owner.`is`(Final): owner.showLocated
                    else: s"{owner.showLocated} or one of its subclasses"
                else: alt.privateWithin.orElse(owner).showLocated

            accessMod = if alt.`is`(Protected): "protected" else: "private"
            within = if alt.privateWithin.exists: i"[{alt.privateWithin.name}]" else: ""
            whyNot.append(i"\n          |  {accessMod}{within} {alt} can only be accessed from {location}.")
            if inTrait:
                whyNot.append:
                    i"\n          |  The code of {cls} is not in a subclass of {alt.protectedOwner} on the JVM."
        i"{whatCanNot} be accessed as a member of {pre}{where}.{whyNot}"

    open def explain(using Context) = ""

open class InlineGivenShouldNotBeFunction()(using Context) extends SyntaxMsg(InlineGivenShouldNotBeFunctionID):
    open def msg(using Context) =
        i"An inline given alias with a function value as right-hand side can significantly increase\n       |generated code size. You should either drop the `inline` or rewrite the given with an\n       |explicit `apply` method."

    open def explain(using Context) =
        i"A function value on the right-hand side of an inline given alias expands to\n       |an anonymous class. Each application of the inline given will then create a\n       |fresh copy of that class, which can increase code size in surprising ways.\n       |For that reason, functions are discouraged as right hand sides of inline given aliases.\n       |You should either drop `inline` or rewrite to an explicit `apply` method. E.g.\n       |\n       |    inline given Conversion[A, B] = x => x.toB\n       |\n       |should be re-formulated as\n       |\n       |    given Conversion[A, B] with\n       |      inline def apply(x: A) = x.toB\n     "

open class InlinedAnonClassWarning()(using Context) extends Message(InlinedAnonClassWarningID):
    open def kind = MessageKind.PotentialIssue

    open def msg(using Context) =
        "New anonymous class definition will be duplicated at each inline site"

    open def explain(using Context) =
        i"Anonymous class will be defined at each use site, which may lead to a larger number of classfiles.\n      |\n      |To inline class definitions, you may provide an explicit class name to avoid this warning."

open class ValueDiscarding(tp: Type)(using Context) extends Message(ValueDiscardingID):
    open def kind = MessageKind.PotentialIssue

    open def msg(using Context) =
        i"discarded non-Unit value of type {tp.widen}. Add `: Unit` to discard silently."

    open def explain(using Context) = ""

open class UnusedNonUnitValue(tp: Type)(using Context) extends Message(UnusedNonUnitValueID):
    open def kind = MessageKind.PotentialIssue
    open def msg(using Context) = i"unused value of type {tp}"
    open def explain(using Context) = ""

open class MatchTypeNoCases(casesText: String)(using Context) extends TypeMsg(MatchTypeNoCasesID):
    open def msg(using Context) = i"Match type reduction {casesText}"
    open def explain(using Context) = ""

open class MatchTypeScrutineeCannotBeHigherKinded(tp: Type)(using Context) extends TypeMsg(MatchTypeScrutineeCannotBeHigherKindedID):
    open def msg(using Context) = i"the scrutinee of a match type cannot be higher-kinded"
    open def explain(using Context) = ""

open class MatchTypeLegacyPattern(errorText: String)(using Context) extends TypeMsg(MatchTypeLegacyPatternID):
    open def msg(using Context) = errorText
    open def explain(using Context) = ""

open class ClosureCannotHaveInternalParameterDependencies(mt: Type)(using Context) extends TypeMsg(ClosureCannotHaveInternalParameterDependenciesID):
    open def msg(using Context) =
        i"cannot turn method type {mt} into closure\n         |because it has internal parameter dependencies"

    open def explain(using Context) = ""

open class ImplausiblePatternWarning(pat: tpd.Tree, selType: Type)(using Context) extends TypeMsg(ImplausiblePatternWarningID):
    open def msg(using Context) =
        i"|Implausible pattern:\n          |{pat}  could match selector of type  {selType}\n          |only if there is an `equals` method identifying elements of the two types."

    open def explain(using Context) = ""

open class UnstableInlineAccessor(accessed: Symbol, accessorTree: tpd.Tree)(using Context) extends Message(UnstableInlineAccessorID):
    open def kind = MessageKind.Compatibility
    open def msg(using Context) = i"Unstable inline accessor {accessor.name} was generated in {where}."

    open def explain(using Context) =
        i"Access to non-public {accessed} causes the automatic generation of an accessor.\n       |This accessor is not stable, its name may change or it may disappear\n       |if not needed in a future version.\n       |\n       |To make sure that the inlined code is binary compatible you must make sure that\n       |{accessed} is public in the binary API.\n       | * Option 1: Annotate {accessed} with @publicInBinary\n       | * Option 2: Make {accessed} public\n       |\n       |This change may break binary compatibility if a previous version of this\n       |library was compiled with generated accessors. Binary compatibility should\n       |be checked using MiMa. If binary compatibility is broken, you should add the\n       |old accessor explicitly in the source code. The following code should be\n       |added to {where}:\n       |  @publicInBinary private[{within}] {accessorTree.show}\n       |"

    private def accessor = accessorTree.symbol

    private def where =
        if accessor.owner.name.isPackageObjectName: s"package {within}"
        else if accessor.owner.`is`(Module): s"object {within}"
        else: s"class {within}"

    private def within =
        if accessor.owner.name.isPackageObjectName: accessor.owner.owner.name.stripModuleClassSuffix
        else: accessor.owner.name.stripModuleClassSuffix

open class VolatileOnVal()(using Context) extends SyntaxMsg(VolatileOnValID):
    #[protected]# open def msg(using Context): String = "values cannot be volatile"
    #[protected]# open def explain(using Context): String = ""

open class ConstructorProxyNotValue(sym: Symbol)(using Context) extends TypeMsg(PhantomSymbolNotValueID):
    #[protected]# open def msg(using Context): String =
        i"constructor proxy {sym} cannot be used as a value"

    #[protected]# open def explain(using Context): String =
        i"A constructor proxy is a symbol made up by the compiler to represent a non-existent\n       |factory method of a class. For instance, in\n       |\n       |   class C(x: Int)\n       |\n       |C does not have an apply method since it is not a case class. Yet one can\n       |still create instances with applications like `C(3)` which expand to `new C(3)`.\n       |The `C` in this call is a constructor proxy. It can only be used as applications\n       |but not as a stand-alone value."

open class ContextBoundCompanionNotValue(sym: Symbol)(using Context) extends TypeMsg(PhantomSymbolNotValueID):
    #[protected]# open def msg(using Context): String =
        i"context bound companion {sym} cannot be used as a value"

    #[protected]# open def explain(using Context): String =
        i"A context bound companion is a symbol made up by the compiler to represent the\n       |witness or witnesses generated for the context bound(s) of a type parameter or type.\n       |For instance, in\n       |\n       |   class Monoid extends SemiGroup:\n       |     type Self\n       |     def unit: Self\n       |\n       |   type A: Monoid\n       |\n       |there is just a type `A` declared but not a value `A`. Nevertheless, one can write\n       |the selection `A.unit`, which works because the compiler created a context bound\n       |companion value with the (term-)name `A`. However, these context bound companions\n       |are not values themselves, they can only be referred to in selections."

open class DummyCaptureParamNotValue(sym: Symbol)(using Context) extends TypeMsg(PhantomSymbolNotValueID):
    #[protected]# open def msg(using Context): String =
        i"dummy term capture parameter {sym} cannot be used as a value"

    #[protected]# open def explain(using Context): String =
        i"A term capture parameter is a symbol made up by the compiler to represent a reference\n       |to a real capture parameter in capture sets. For instance, in\n       |\n       |   class A:\n       |     type C^\n       |\n       |there is just a type `A` declared but not a value `A`. Nevertheless, one can write\n       |the selection `(a: A).C` and use a a value, which works because the compiler created a\n       |term capture parameter for `C`. However, these term capture parameters are not real values,\n       |they can only be referred in capture sets."

open class UnusedSymbol(errorText: String, open val actions: List[CodeAction] = Nil)(using Context) extends Message(UnusedSymbolID):
    open def kind = MessageKind.UnusedSymbol
    override open def msg(using Context) = errorText
    override open def explain(using Context) = ""
    override open def actions(using Context) = self.actions

object UnusedSymbol:
    def imports(actions: List[CodeAction])(using Context): UnusedSymbol =
        UnusedSymbol(i"unused import", actions)

    def localDefs(using Context): UnusedSymbol = UnusedSymbol(i"unused local definition")

    def localVars(using Context): UnusedSymbol =
        UnusedSymbol(i"local variable was mutated but not read")

    def explicitParams(sym: Symbol)(using Context): UnusedSymbol =
        UnusedSymbol(i"unused explicit parameter{paramAddendum(sym)}")

    def implicitParams(sym: Symbol)(using Context): UnusedSymbol =
        UnusedSymbol(i"unused implicit parameter{paramAddendum(sym)}")

    def incorrectUnused(sym: Symbol)(using Context): UnusedSymbol =
        UnusedSymbol(i"incorrect @unused annotation on {sym}")

    def privateMembers(using Context): UnusedSymbol = UnusedSymbol(i"unused private member")

    def privateVars(using Context): UnusedSymbol =
        UnusedSymbol(i"private variable was mutated but not read")

    def patVars(using Context): UnusedSymbol = UnusedSymbol(i"unused pattern variable")

    def unsetLocals(using Context): UnusedSymbol =
        UnusedSymbol(i"unset local variable, consider using an immutable val instead")

    def unsetPrivates(using Context): UnusedSymbol =
        UnusedSymbol(i"unset private variable, consider using an immutable val instead")

    private def paramAddendum(sym: Symbol)(using Context): String =
        if sym.denot.owner.`is`(ExtensionMethod): i" in extension {sym.denot.owner}" else: ""

open class NonNamedArgumentInJavaAnnotation(using Context) extends SyntaxMsg(NonNamedArgumentInJavaAnnotationID):
    override #[protected]# open def msg(using Context): String =
        "Named arguments are required for Java defined annotations" + Message.rewriteNotice("This", version = SourceVersion.`3.6-migration`)

    override #[protected]# open def explain(using Context): String =
        i"Starting from Scala 3.6.0, named arguments are required for Java defined annotations.\n        |Java defined annotations don't have an exact constructor representation\n        |and we previously relied on the order of the fields to create one.\n        |One possible issue with this representation is the reordering of the fields.\n        |Lets take the following example:\n        |\n        |  public @interface Annotation {{\n        |    int a() default 41;\n        |    int b() default 42;\n        |  }}\n        |\n        |Reordering the fields is binary-compatible but it might affect the meaning of @Annotation(1)\n        "
end NonNamedArgumentInJavaAnnotation

class QuotedTypeMissing(tpe: Type)(using Context) extends StagingMessage(QuotedTypeMissingID):
    private def witness = defn.QuotedTypeClass.typeRef.appliedTo(tpe)

    override #[protected]# def msg(using Context): String =
        i"Reference to {tpe} within quotes requires a given {witness} in scope"

    override #[protected]# def explain(using Context): String =
        i"Referencing `{tpe}` inside a quoted expression requires a `{witness}` to be in scope.\n        |Since Scala is subject to erasure at runtime, the type information will be missing during the execution of the code.\n        |`{witness}` is therefore needed to carry `{tpe}`'s type information into the quoted code.\n        |Without an implicit `{witness}`, the type `{tpe}` cannot be properly referenced within the expression.\n        |To resolve this, ensure that a `{witness}` is available, either through a context-bound or explicitly.\n        |"
end QuotedTypeMissing

class CannotInstantiateQuotedTypeVar(symbol: Symbol)(using patternCtx: Context) extends StagingMessage(CannotInstantiateQuotedTypeVarID):
    override #[protected]# def msg(using Context): String =
        i"Quoted pattern type variable `{symbol.name}` cannot be instantiated.\n      |If you meant to refer to a class named `{symbol.name}`, wrap it in backticks.\n      |If you meant to introduce a binding, this is not allowed after `new`. You might\n      |want to use the lower-level `quotes.reflect` API instead.\n      |Read more about type variables in quoted pattern in the Scala documentation:\n      |https://docs.scala-lang.org/scala3/guides/macros/quotes.html#type-variables-in-quoted-patterns\n    "

    override #[protected]# def explain(using Context): String = ""

class DeprecatedAssignmentSyntax(key: Name, value: untpd.Tree)(using Context) extends SyntaxMsg(DeprecatedAssignmentSyntaxID):
    override #[protected]# def msg(using Context): String =
        i"Deprecated syntax: since 3.7 this is interpreted as a named tuple with one element,\n      |not as an assignment.\n      |\n      |To assign a value, use curly braces: `{{{key} = {value}}}`." + Message.rewriteNotice("This", version = SourceVersion.`3.6-migration`)

    override #[protected]# def explain(using Context): String = ""

open class DeprecatedInfixNamedArgumentSyntax()(using Context) extends SyntaxMsg(DeprecatedInfixNamedArgumentSyntaxID):
    open def msg(using Context) =
        i"Deprecated syntax: infix named arguments lists are deprecated; since 3.7 it is interpreted as a single named tuple argument.\n       |To avoid this warning, either remove the argument names or use dotted selection." + Message.rewriteNotice("This", version = SourceVersion.`3.7-migration`)

    open def explain(using Context) = ""

open class GivenSearchPriorityWarning(pt: Type, cmp: Int, prev: Int, winner: TermRef, loser: TermRef, isLastOldVersion: Boolean)(using Context) extends Message(GivenSearchPriorityID):
    open def kind = MessageKind.PotentialIssue

    open def choice(nth: String, c: Int) =
        if c == 0: "none - it's ambiguous" else: s"the {nth} alternative"

    val (change, whichChoice) =
        if isLastOldVersion: ("will change in the future release", "Current choice ")
        else: ("has changed", "Previous choice")

    open def warningMessage: String =
        i"Given search preference for {pt} between alternatives\n       |  {loser}\n       |and\n       |  {winner}\n       |{change}.\n       |{whichChoice}       : {choice("first", prev)}\n       |Choice from Scala 3.7 : {choice("second", cmp)}"

    open def migrationHints: String =
        i"Suppress this warning by choosing -source 3.5, -source 3.7, or\n       |by using @annotation.nowarn(\"id=205\")"

    open def ambiguousNote: String = i"\n       |\n       |Note: {warningMessage}"
    open def msg(using Context) = i"{warningMessage}\n       |\n       |{migrationHints}"
    open def explain(using Context) = ""

class EnumMayNotBeValueClasses(sym: Symbol)(using Context) extends SyntaxMsg(EnumMayNotBeValueClassesID):
    def msg(using Context): String = i"{sym} may not be a value class"
    def explain(using Context) = ""
end EnumMayNotBeValueClasses

open class IllegalUnrollPlacement(origin: Option[Symbol])(using Context) extends DeclarationMsg(IllegalUnrollPlacementID):
    open def msg(using Context) =
        match origin:
        case `None`: "@unroll is only allowed on a method parameter"
        case Some(method):
            isCtor = method.isConstructor

            def what =
                if isCtor: i"a {if method.owner.`is`(Trait): "trait" else: "class"} constructor"
                else: i"method {method.name}"

            prefix = s"Cannot unroll parameters of {what}"
            if method.isLocal: i"{prefix} because it is a local method"
            else if not method.isEffectivelyFinal: i"{prefix} because it can be overridden"
            else if isCtor and method.owner.`is`(Trait): i"implementation restriction: {prefix}"
            else if method.owner.companionClass.`is`(CaseClass):
                i"{prefix} of a case class companion object: please annotate the class constructor instead"
            else:
                assert(method.owner.`is`(CaseClass))
                i"{prefix} of a case class: please annotate the class constructor instead"

    open def explain(using Context) = ""
end IllegalUnrollPlacement

open class BadFormatInterpolation(errorText: String)(using Context) extends Message(FormatInterpolationErrorID):
    open def kind = MessageKind.Interpolation
    #[protected]# open def msg(using Context) = errorText
    #[protected]# open def explain(using Context) = ""

open class MatchIsNotPartialFunction(using Context) extends SyntaxMsg(MatchIsNotPartialFunctionID):
    #[protected]# open def msg(using Context) =
        "match expression in result of block will not be used to synthesize partial function"

    #[protected]# open def explain(using Context) =
        i"A `PartialFunction` can be synthesized from a function literal if its body is just a pattern match.\n       |\n       |For example, `collect` takes a `PartialFunction`.\n       |  (1 to 10).collect(i => i match {{ case n if n % 2 == 0 => n }})\n       |is equivalent to using a \"pattern-matching anonymous function\" directly:\n       |  (1 to 10).collect {{ case n if n % 2 == 0 => n }}\n       |Compare an operation that requires a `Function1` instead:\n       |  (1 to 10).map {{ case n if n % 2 == 0 => n case n => n + 1 }}\n       |\n       |As a convenience, the \"selector expression\" of the match can be an arbitrary expression:\n       |  List(\"1\", \"two\", \"3\").collect(x => Try(x.toInt) match {{ case Success(i) => i }})\n       |In this example, `isDefinedAt` evaluates the selector expression and any guard expressions\n       |in the pattern match in order to report whether an input is in the domain of the function.\n       |\n       |However, blocks of statements are not supported by this idiom:\n       |  List(\"1\", \"two\", \"3\").collect: x =>\n       |    val maybe = Try(x.toInt) // statements preceding the match\n       |    maybe match\n       |    case Success(i) if i % 2 == 0 => i // throws MatchError on cases not covered\n       |\n       |This restriction is enforced to simplify the evaluation semantics of the partial function.\n       |Otherwise, it might not be clear what is computed by `isDefinedAt`.\n       |\n       |Efficient operations will use `applyOrElse` to avoid computing the match twice,\n       |but the `apply` body would be executed \"per element\" in the example."

class PointlessAppliedConstructorType(tpt: untpd.Tree, args: List[untpd.Tree], tpe: Type)(using Context) extends TypeMsg(PointlessAppliedConstructorTypeID):
    override #[protected]# def msg(using Context): String =
        act = i"{tpt}({args.map(_.show).mkString(", ")})"
        i"|Applied constructor type {act} has no effect.\n        |The resulting type of {act} is the same as its base type, namely: {tpe}".stripMargin

    override #[protected]# def explain(using Context): String =
        i"|Applied constructor types are used to ascribe specialized types of constructor applications.\n        |To benefit from this feature, the constructor in question has to have a more specific type than the class itself.\n        |\n        |If you want to track a precise type of any of the class parameters, make sure to mark the parameter as `tracked`.\n        |Otherwise, you can safely remove the argument list from the type.\n        |"

class OnlyFullyDependentAppliedConstructorType()(using Context) extends TypeMsg(OnlyFullyDependentAppliedConstructorTypeID):
    override #[protected]# def msg(using Context): String =
        i"Applied constructor type can only be used with classes where all parameters in the first parameter list are tracked"

    override #[protected]# def explain(using Context): String = ""

class IllegalContextBounds(using Context) extends SyntaxMsg(IllegalContextBoundsID):
    override #[protected]# def msg(using Context): String =
        i"Context bounds are not allowed in this position"

    override #[protected]# def explain(using Context): String = ""

class NamedPatternNotApplicable(selectorType: Type)(using Context) extends PatternMatchMsg(NamedPatternNotApplicableID):
    override #[protected]# def msg(using Context): String =
        i"Named patterns cannot be used with {selectorType}, because it is not a named tuple or case class"

    override #[protected]# def explain(using Context): String = ""

open class UnnecessaryNN(reason: String, sourcePosition: SourcePosition)(using Context) extends SyntaxMsg(UnnecessaryNNID):
    "  @param reason            The reason for the unnecessary null. The warning given to the user will be i\"\"\"\"Unnecessary .nn: \\$reason\"\"\"\n @param sourcePosition   The sourcePosition of the qualifier"
    override open def msg(using Context) = i"Unnecessary .nn: {reason}"
    override open def explain(using Context) = ""

    private val nnSourcePosition =
        sourcePosition.withSpan:
            Span(sourcePosition.span.end, sourcePosition.span.end + 3, sourcePosition.span.end)

    override open def actions(using Context) =
        List:
            CodeAction(
                title = "Remove unnecessary .nn",
                description = `None`,
                patches = List(ActionPatch(nnSourcePosition, ""))
            )

class ErasedNotPure(tree: tpd.Tree, isArgument: Boolean, isImplicit: Boolean)(using Context) extends TypeMsg(ErasedNotPureID):
    def what =
        if isArgument: s"{if isImplicit: "implicit " else: ""}argument to an erased parameter"
        else: "right-hand-side of an erased value"

    override #[protected]# def msg(using Context): String = i"{what} fails to be a pure expression"

    override #[protected]# def explain(using Context): String =
        def alternatives =
            if tree.symbol == defn.Compiletime_erasedValue:
                i"An accepted (but unsafe) alternative for this expression uses function\n           |\n           |      caps.unsafe.unsafeErasedValue\n           |\n           |instead."
            else:
                "A pure expression is an expression that is clearly side-effect free and terminating.\n          |Some examples of pure expressions are:\n          |  - literals,\n          |  - references to values,\n          |  - side-effect-free instance creations,\n          |  - applications of inline functions to pure arguments."

        i"The {what} must be a pure expression, but I found:\n       |\n       |  {tree}\n       |\n       |This expression is not classified to be pure.\n       |{alternatives}"
end ErasedNotPure

class IllegalErasedDef(sym: Symbol)(using Context) extends TypeMsg(IllegalErasedDefID):
    override #[protected]# def msg(using Context): String =
        def notAllowed = "`erased` is not allowed for this kind of definition."
        def result = if sym.`is`(Method): " result" else: ""
        if sym.`is`(Erased): notAllowed
        else:
            i"{sym} is implicitly `erased` since its{result} type extends trait `compiletime.Erased`.\n         |But {notAllowed}"

    override #[protected]# def explain(using Context): String =
        "Only non-lazy immutable values can be `erased`"
end IllegalErasedDef

class DefaultShadowsGiven(name: Name)(using Context) extends TypeMsg(DefaultShadowsGivenID):
    override #[protected]# def msg(using Context): String =
        i"Argument for implicit parameter {name} was supplied using a default argument."

    override #[protected]# def explain(using Context): String =
        "Usually the given in scope is intended, but you must specify it after explicit `using`."

class RecurseWithDefault(name: Name)(using Context) extends TypeMsg(RecurseWithDefaultID):
    override #[protected]# def msg(using Context): String =
        i"Recursive call used a default argument for parameter {name}."

    override #[protected]# def explain(using Context): String =
        "It's more explicit to pass current or modified arguments in a recursion."

class EncodedPackageName(name: Name)(using Context) extends SyntaxMsg(EncodedPackageNameID):
    override #[protected]# def msg(using Context): String =
        i"The package name `{name}` will be encoded on the classpath, and can lead to undefined behaviour."

    override #[protected]# def explain(using Context): String =
        i"Tools may not handle directories whose names differ from their corresponding package names.\n       |For example, `p-q` is encoded as `p$minusq` when written to the file system.\n       |\n       |Package objects derive their names from the file names, so files such as `myfile.test.scala`\n       |or `myfile-test.scala` can produce encoded names for the generated package objects.\n       |\n       |In this case, the name `{name}` is encoded as `{name.encode}`."

class CannotBeIncluded(added: Capability | CaptureSet, target: CaptureSet, #[ The original set where elements cannot be included ]# realTarget: CaptureSet, #[ The underlying set of an IncludeFailure ]# notes: List[Note], targetOwner: Symbol, provenance: => String)(using Context) extends CapturesMessage(CannotBeIncludedID):
    def msg(using Context): String =
        prefix =
            match added:
            case (added: Capability): i"`{added.showAsCapability}` cannot be referenced here; it is not"
            case (added: CaptureSet):
                addedDescription = if added.description.isEmpty: "" else: i" {added.description}"
                if added.elems.size == 1:
                    i"Reference `{added.elems.nth(0).showAsCapability}`{addedDescription} is not"
                else: i"References {added}{addedDescription} are not all"

        def needsUseStr =
            if target.isAlwaysEmpty and (targetOwner.isClass or targetOwner.isConstructor):
                val (suffix, loc) =
                    if targetOwner.isClass: ("", targetOwner) else: (" initially", targetOwner.owner)
                def useStr(c: Capability) = c.showAsCapability + suffix

                usedStr =
                    match added:
                    case (added: Capability): i"{useStr(added)}"
                    case (added: CaptureSet): i"{added.elems.toList.map(useStr).mkString(", ")}"

                if loc.isPackageObject:
                    i"\n            |\n            |The top-level definitions should be wrapped in an object with a uses clause:\n            |\n            |    uses {usedStr}"
                else:
                    i"\n            |\n            |External uses should be declared explicitly with a uses clause in {loc}:\n            |\n            |    uses {usedStr}"
            else: ""

        def notesStr: String = notes.map(_.render).mkString
        provisional = realTarget.isProvisionallySolved
        kind = if provisional: "previously estimated\n" else: "allowed "

        # Show target instead of real target if that is more informative; i.e.
        # real target has no description, but target has a description or a provenance
        # for target exists. Always show realTarget under provisional, so we see
        # which was the root cause for a recompile.
        shownTarget =
            if provisional or realTarget.description.nonEmpty or target.description.isEmpty and provenance.isEmpty:
                realTarget
            else if realTarget.isConst and not target.isConst: target.asVar.withElems(realTarget.elems)
            else: target

        val provenanceStr: String = if shownTarget.description.isEmpty: provenance else: ""
        i"{prefix} included in the {kind}capture set {shownTarget}{provenanceStr}.{notesStr}{needsUseStr}"

    def explain(using Context) = ""

class OverrideClass(using Context) extends SyntaxMsg(OverrideClassID):
    override #[protected]# def msg(using Context) =
        "`override` modifier is deprecated for classes and traits"

    override #[protected]# def explain(using Context) =
        i"Instead of overriding a type alias with a class type, use an alias of the class.\n       |For example, instead of `override class C`, use `override type C = CImpl; class CImpl`."

class TypeParameterShadowsType(shadow: Symbol, parent: Symbol, shadowed: Symbol)(using Context) extends NamingMsg(TypeParameterShadowsTypeID):
    override #[protected]# def msg(using Context): String =
        if shadowed.exists:
            i"Type parameter {shadow.name} for {parent} shadows the type defined by {shadowed.showLocated}"
        else:
            i"Type parameter {shadow.name} for {parent} shadows an explicitly renamed type : {shadow.name}"

    override #[protected]# def explain(using Context): String =
        i"A type parameter shadows another type that is already in scope.\n       |This can lead to confusion and potential errors.\n       |Consider renaming the type parameter to avoid the shadowing."

class PrivateShadowsType(shadow: Symbol, shadowed: Symbol)(using Context) extends NamingMsg(PrivateShadowsTypeID):
    override #[protected]# def msg(using Context): String =
        i"{shadow.showLocated} shadows field {shadowed.name} inherited from {shadowed.owner}"

    override #[protected]# def explain(using Context): String =
        i"A private field shadows an inherited field with the same name.\n       |This can lead to confusion as the inherited field becomes inaccessible.\n       |Consider renaming the private field to avoid the shadowing."

open class AmbiguousTemplateName(tree: NamedDefTree[?])(using Context) extends SyntaxMsg(AmbiguousTemplateNameID):
    override #[protected]# open def msg(using Context) =
        i"name `{tree.name}` should be enclosed in backticks"

    override #[protected]# open def explain(using Context): String =
        "Names with trailing operator characters may fuse with a subsequent colon if not set off by backquotes or spaces."

open class IndentationWarning(isLeft: Boolean = False, before: String = "", missing: *Token)(using Context) extends SyntaxMsg(IndentationWarningID):
    override #[protected]# open def msg(using Context) =
        s"Line is indented too far to the {if isLeft: "left" else: "right"}, or a {missing.map(showToken).mkString(" or ")} is missing{if not before.isEmpty: i" before:\n\n{before}" else: ""}"

    override #[protected]# open def explain(using Context): String =
        "Indentation that does not reflect syntactic nesting may be due to a typo such as missing punctuation."

class IllegalIdentifier(name: Name)(using Context) extends SyntaxMsg(IllegalIdentifierID):
    override #[protected]# def msg(using Context): String =
        match name:
        case nme.CONSTRUCTOR | nme.STATIC_CONSTRUCTOR:
            "Illegal backquoted identifier: `<init>` and `<clinit>` are forbidden"
        case _:
            i"The identifier `{name}` should not contain `$`, which is reserved for internal compiler use."

    override #[protected]# def explain(using Context): String =
        match name:
        case nme.CONSTRUCTOR | nme.STATIC_CONSTRUCTOR:
            "Names can include unusual characters when enclosed in backquotes, but `<init>` and `<clinit>` are reserved."
        case _:
            i"User identifiers may be encoded with embedded `$`, and other compiler artifacts\n         |may rely on using `$` with specific meanings.\n         |\n         |The prohibition against explicit `$` may be ignored by enclosing the identifier in backquotes\n         |at the definition site."

open class ConcreteClassHasUnimplementedMethods(clazz: ClassSymbol, missingMethods: List[Symbol], addendum: String, methodActions: List[CodeAction])(using Context) extends Message(ConcreteClassHasUnimplementedMethodsID), NoDisambiguation:
    open def kind = MessageKind.Declaration

    private def showDecl(sym: Symbol)(using Context): String =
        sym.asSeenFrom(clazz.thisType).mapInfo(_.withCleanParamNames).showDcl

    private def prelude(using Context): String =
        if clazz.isAnonymousClass or clazz.`is`(Module): "object creation impossible"
        else if clazz.`is`(Synthetic): "instance cannot be created"
        else: s"{clazz} needs to be abstract"

    private def renderMissingMethods(using Context): List[String] =
        grouped = missingMethods.groupBy(_.owner).toList
        grouped.sortBy(_._1.name).map:
            case (owner, members):
                sigs = members.sortBy(_.name).map(s => s"- {showDecl(s)}")
                s"Members declared in {owner.fullName}:\n         |{sigs.mkString("\n")}".stripMargin

    open def msg(using Context) =
        match missingMethods:
        case single :: Nil:
            notDefined = s"{showDecl(single)} in {single.owner.showLocated} is not defined"
            s"{prelude}, since {notDefined}{addendum}"
        case _:
            s"{prelude}, since it has {missingMethods.size} unimplemented members.\n         |\n         |{renderMissingMethods.mkString("\n\n")}".stripMargin

    open def explain(using Context) = ""
    override open def actions(using Context) = methodActions

open class UseOfAnyMethodAsInterpolator(interpolator: Name)(using Context) extends Message(UseOfAnyMethodAsInterpolatorID):
    open def kind = MessageKind.PotentialIssue
    open def msg(using Context) = i"Interpolator {interpolator} resolves to a method from Any"

    open def explain(using Context) =
        i"String interpolation resolves to methods calls on {hl("StringContext")},\n       |which can target methods declared by {hl("Any")} such as {hl(i"{interpolator}")}.\n       |This is unlikely to be what you intended."

class IllegalUseOfSpecialized(using Context) extends SyntaxMsg(IllegalUseOfSpecializedID):
    override #[protected]# def msg(using Context): String =
        i"Specialized may only be used as a context bound"

    override #[protected]# def explain(using Context): String =
        i"Specialized allows for a performance improvement by specializing generic type parameters\n        to avoid boxing/unboxing. It should only be used as a context (typeclass) bound on a\n        generic type in inline traits or inline methods:\n\n        inline trait Vec[T: Specialized](val x: T)\n\n        inline def foo[T: Specialized](v: Vec[T]) = v.x\n\n        In this instance it was used in a way which is unsupported, such as\n        trying to create a type synonym or a value with explicit type Specialized[X].\n      "

class IllegalVarianceInSpecializedTraitsNote(using Context) extends Note:
    """ Shows up as a TypeError (in the notes field) if variance is attempted
        in a way which is incompatible with specialized traits.
    """
    def render(using Context): String =
        i"\n    This use of variance is incompatible with specialized traits.\n\n    Specialized traits achieve a performance gain through a special erasure.\n    - Primitives are specialized: Foo[Int] erases to Foo$sp$Int\n    - Reference types are specialized to the highest non-top class: Foo[Lion] erases to Foo$sp$Animal\n    - Top classes are erased normally: Foo[Any] / Foo[AnyVal] / Foo[Object] / Foo[AnyRef] erase to Foo.\n    This means that variance patterns that cross these erasure categories will fail at\n    runtime due to a ClassCastException, so they are not permitted.\n\n    Please see the docs for more information on how specialized traits are erased.\n    Suggested fixes:\n      - Make the type of the target site more general e.g. Foo[Object] instead of Foo[Animal].\n      - Reconsider if you really need to use Nothing / Object / Any / AnyRef / AnyVal in your code.\n      - Remove Specialized from the definition of the corresponding parameter.\n    "

    override def covers(other: Note)(using Context): Boolean =
        other.isInstanceOf[IllegalVarianceInSpecializedTraitsNote]

class VarianceInSpecializedTraitsLimitation(using Context) extends Message(VarianceInSpecializedTraitsLimitationID):
    override def kind = MessageKind.PotentialIssue

    override #[protected]# def msg(using Context): String =
        i"Type parameter is both Specialized and variant. This imposes additional typing restrictions."

    override #[protected]# def explain(using Context): String =
        i"Specialized traits achieve a performance gain through a special erasure.\n    - Primitives are specialized: Foo[Int] erases to Foo$sp$Int\n    - Reference types are specialized to the highest non-top class: Foo[Lion] erases to Foo$sp$Animal\n    - Top classes are erased normally: Foo[Any] / Foo[AnyVal] / Foo[Object] / Foo[AnyRef] erase to Foo.\n    This means that certain variance patterns that cross these erasure categories will fail at\n    runtime due to a ClassCastException, so they are not permitted.\n\n    For example, treating Foo[Any] as Foo[Animal] via contravariance is not allowed with Specialized.\n\n    Please see the docs for more information on how specialized traits are erased.\n\n    If you accept this limitation you can silence this warning with @nowarn. For example:\n\n    @nowarn(\"id=E{VarianceInSpecializedTraitsLimitationID.errorNumber}\")\n    inline trait Foo[-T: Specialized]:\n\n    Otherwise, remove Specialized, or remove the variance.\n    "

open class UnreasonableCatch(tpe: Option[Type])(using Context) extends Message(UnreasonableCatchID):
    open def kind = MessageKind.PotentialIssue

    open def msg(using Context) =
        match tpe:
        case Some(t): i"Catching {t} can lead to unexpected behavior"
        case `None`: i"Catching everything can lead to unexpected behavior"

    open def explain(using Context) =
        i"Catching {hl("Error")} subclasses, including by catching all {hl("Throwable")}s,\n       |can lead to unexpected behavior because an {hl("Error")} being thrown indicates\n       |an unrecoverable problem.\n       |The JDK documentation states that \"a reasonable application should not\n       |try to catch\" {hl("Error")}s, and on some platforms such as Scala.js,\n       |such errors will immediately terminate the application and cannot be caught."

class InferUnionWarning(tp: Type)(using Context) extends Message(ErrorMessageID.InferUnionWarningID):
    def kind: MessageKind = MessageKind.Type

    def msg(using Context): String =
        i"A type argument was inferred to be union type {tp}\n       |This may indicate a programming error.\n       |"

    def explain(using Context): String = ""
