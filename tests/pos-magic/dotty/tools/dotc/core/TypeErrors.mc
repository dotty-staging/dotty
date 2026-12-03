# package dotty.tools
# package dotc
# package core
from .Types import *
from .Symbols import *
from .Flags import *
from .Names import *
from .Contexts import *
from .SymDenotations import *
from .Denotations import *
from .Decorators import *
from .reporting import *
from .reporting.messages import CyclicReferenceInvolving, CyclicReferenceInvolvingImplicit, OverloadedOrRecursiveMethodNeedsResultType, RecursiveValueNeedsResultType, TermMemberNeedsResultTypeForImplicitSearch
from .ast import untpd
from .util import Property
from .config.Printers import cyclicErrors, noPrinter
from .collection import mutable

abstract class TypeError(using creationContext: Context) extends Exception(""):
    open def computeStackTrace: Boolean =
        """ Will the stack trace of this exception be filled in?
            This is expensive and only useful for debugging purposes.
        """
        ctx.debug or (cyclicErrors != noPrinter and self.isInstanceOf[CyclicReference] and not (ctx.mode `is` Mode.CheckCyclic)) or ctx.settings.YdebugTypeError.value or ctx.settings.YdebugError.value or ctx.settings.YdebugUnpickling.value
        or ctx.settings.YdebugCyclic.value

    override open def fillInStackTrace(): Throwable =
        if computeStackTrace: super.fillInStackTrace() else: self

    def toMessage(using Context): Message
    """ Convert to message. This takes an additional Context, so that we
        use the context when the message is first produced, i.e. when the TypeError
        is handled. This makes a difference for CyclicErrors since we need to know
        the context where the completed symbol is referenced, but the creation
        context of the CyclicReference is the completion context for the symbol.
        See i2887b for a test case, where we want to see
        "recursive or overloaded method needs result type".
    """

    override open def getMessage: String =
        """ Uses creationContext to produce the message"""
        try: toMessage.message
        except Exception: "TypeError"

object TypeError:
    def apply(msg: Message)(using Context) =
        new TypeError:
            def toMessage(using Context) = msg
end TypeError

open class MalformedType(pre: Type, denot: Denotation, absMembers: Set[Name])(using Context) extends TypeError:
    open def toMessage(using Context) =
        em"malformed type: {pre} is not a legal prefix for {denot} because it contains abstract type member{if (absMembers.size == 1): "" else: "s"} {absMembers.mkString(", ")}"

open class MissingType(open val pre: Type, open val name: Name)(using Context) extends TypeError:
    open def reason(using Context): String =
        def missingClassFile = "The classfile defining the type might be missing from the classpath"
        cls = pre.classSymbol

        givenSelf =
            match cls:
            case (cls: ClassSymbol): cls.givenSelfType
            case _: NoType

        match pre:
        case (pre: ThisType) if pre.cls.givenSelfType.exists:
            i"{missingClassFile}\n           |or the self type of {pre} might not contain all transitive dependencies"
        case _ if givenSelf.exists and givenSelf.member(name).exists:
            i"{name} exists as a member of the self type {givenSelf} of {cls}\n           |but it cannot be called on a receiver whose type does not extend {cls}"
        case _ if pre.baseClasses.exists(_.findMember(name, pre, Private, EmptyFlags).exists):
            i"{name} is a private member in a base class"
        case _: missingClassFile

    override open def toMessage(using Context): Message =
        if ctx.debug: printStackTrace()
        em"Cannot resolve reference to type {pre}.{name}.\n        |{reason}."
end MissingType

open class CyclicReference(open val denot: SymDenotation, open val optTrace: Array[CyclicReference.TraceElement] | Null)(using Context) extends TypeError:
    """This TypeError signals that completing denot encountered a cycle: it asked for denot.info (or similar),
       so it requires knowing denot already.
       @param denot
    """
    var inImplicitSearch: Boolean := False
    open val cycleSym = denot.symbol
    # cycleSym.flags would try completing denot and would fail, but here we can use flagsUNSAFE to detect flags
    # set by the parser.
    open def unsafeFlags = cycleSym.flagsUNSAFE
    open def isMethod = unsafeFlags.`is`(Method)
    open def isVal = not isMethod and cycleSym.isTerm

    override open def toMessage(using Context): Message =
        unsafeFlags = cycleSym.flagsUNSAFE
        isMethod = unsafeFlags.`is`(Method)
        isVal = not isMethod and cycleSym.isTerm

        #[ This CyclicReference might have arisen from asking for `m`'s type while trying to infer it.
         * To try to diagnose this, walk the context chain searching for context in
         * Mode.InferringReturnType for the innermost member without type
         * annotations (!tree.tpt.typeOpt.exists).
        ]#
        def errorMsg(cx: Context): Message =
            if (cx.mode `is` Mode.InferringReturnType):
                match cx.tree:
                case (tree: untpd.ValOrDefDef) if not tree.tpt.typeOpt.exists:
                    if (inImplicitSearch): TermMemberNeedsResultTypeForImplicitSearch(self)
                    else if (isMethod): OverloadedOrRecursiveMethodNeedsResultType(self)
                    else if (isVal): RecursiveValueNeedsResultType(self)
                    else: errorMsg(cx.outer)
                case _: errorMsg(cx.outer)
            else if (cycleSym.isOneOf(GivenOrImplicitVal, butNot = Method) and cycleSym.owner.isTerm):
                CyclicReferenceInvolvingImplicit(self)
            else: CyclicReferenceInvolving(self)
        # Give up and give generic errors.

        errorMsg(ctx)
    end toMessage

object CyclicReference:
    private def traceElements(using Context): Array[TraceElement] | Null =
        run = ctx.run
        if run == None: None
        else:
            trace = run.cyclicReferenceTrace
            if trace == None: None else: trace.toArray

    def apply(denot: SymDenotation)(using Context): CyclicReference =
        ex = new CyclicReference(denot, traceElements)
        if ex.computeStackTrace:
            cyclicErrors.println(s"Cyclic reference involving {denot}")
            sts = ex.getStackTrace.asInstanceOf[Array[StackTraceElement]]
            for elem in sts `take` 200: cyclicErrors.println(elem.toString)
        ex

    type TraceElement = Context ?=> String
    type Trace = mutable.ArrayBuffer[TraceElement]

    inline def trace[T](info: TraceElement)(inline op: => T)(using Context): T =
        run = ctx.run
        traceCycles = run != None and run.cyclicReferenceTrace != None
        try:
            if traceCycles: run.nn.cyclicReferenceTrace.nn += info
            op
        finally: if traceCycles: run.nn.cyclicReferenceTrace.nn.dropRightInPlace(1)

    inline def trace[T](prefix: String, sym: Symbol)(inline op: => T)(using Context): T =
        trace((ctx: Context) ?=> i"{prefix}{sym}")(op)
end CyclicReference

open class UnpicklingError(denot: Denotation, where: String, cause: Throwable)(using Context) extends TypeError:
    override open def toMessage(using Context): Message =
        debugUnpickling =
            match cause:
            case (cause: UnpicklingError): ""
            case _:
                if ctx.settings.YdebugUnpickling.value: cause.getStackTrace().mkString("\n    ", "\n    ", "")
                else: "\n\nRun with -Ydebug-unpickling to see full stack trace."

        em"Could not read definition {denot}{where}. Caused by the following exception:\n        |{cause}{debugUnpickling}"
end UnpicklingError
