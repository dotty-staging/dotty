# package dotty.tools
# package dotc
# package reporting
from .core import *
from .Contexts import *
from .Decorators import *
from .Symbols import *
from .Types import *
from .Flags import *
from .printing import RefinedPrinter, MessageLimiter, ErrorMessageLimiter
from .printing.Texts import Text, Str
from .printing.Formatting import hl
from .config import SourceVersion
from .util import SimpleIdentitySet
from .cc import CaptureSet
from .cc.Capabilities import *
from scala.annotation import threadUnsafe

object Message:
    """ ## Tips for error message generation

        - You can use the `em` interpolator for error messages. It's defined in core.Decorators.
        - You can also use a simple string argument for `error` or `warning` (not for the other variants),
          but the string should not be interpolated or composed of objects that require a
          Context for evaluation.
        - When embedding interpolated substrings defined elsewhere in error messages,
          use `i` and make sure they are defined as def's instead of vals. That way, the
          possibly expensive interpolation will performed only in the case where the message
          is eventually printed. Note: At least during typer, it's common for messages
          to be discarded without being printed. Also, by making them defs, you ensure that
          they will be evaluated in the Message context, which makes formatting safer
          and more robust.
        - For common messages, or messages that might require explanation, prefer defining
          a new `Message` class in file `messages.scala` and use that instead. The advantage is that these
          messages have unique IDs that can be referenced elsewhere.
    """
    def rewriteNotice(what: String, version: SourceVersion | Null = None, options: String = "")(using Context): String =
        if not ctx.mode.`is`(Mode.Interactive):
            sourceStr = if version != None: i"-source {version}" else: ""

            optionStr =
                if options.isEmpty: sourceStr
                else if sourceStr.isEmpty: options
                else: i"{sourceStr} {options}"

            i"\n{what} can be rewritten automatically under -rewrite {optionStr}."
        else: ""

    trait Note:
        """ A note can produce an added string for an error message"""
        open def showAsPrefix(using Context): Boolean = False
        """ Should the note be shown before the actual message or after?
            Default is after.
        """

        def render(using Context): String
        """ The note rendered as part of an error message"""

        open def covers(other: Note)(using Context): Boolean = False
        """ If note N1 covers note N2 then N1 and N2 won't be shown together in
            an error message. Instead we show the note that's strictly better in terms
            of the "covers" partial ordering, or, if there's no strict wionner, the first
            added note.
        """

        open def mentions: SimpleIdentitySet[Capability] = SimpleIdentitySet.empty

    object Note:
        def apply(msg: Context ?=> String) =
            new Note:
                def render(using Context) = msg

    enum Disambiguation:
        case All
        case AllExcept(strs: List[String])
        case `None`

        def recordOK(str: String): Boolean =
            match self:
            case All: True
            case AllExcept(strs): not strs.contains(str)
            case `None`: False
    end Disambiguation

    private type Recorded = Symbol | ParamRef | SkolemType | RootCapability
    private case class SeenKey(str: String, isType: Boolean)

    private class Seen(disambiguate: Disambiguation):
        """ A class that records printed items of one of the types in `Recorded`,
            adds superscripts for disambiguations, and can explain recorded symbols
            in ` where` clause
        """
        private val seen = collection.mutable.Map.empty[SeenKey, List[Recorded]].withDefaultValue(Nil)
        var nonSensical := False

        private var disambi := disambiguate
        """ If false, stop all recordings"""

        def isActive = disambi != Disambiguation.`None`

        def disable() =
            """ Clear all entries and stop further entries to be added"""
            seen.clear()
            disambi := Disambiguation.`None`

        def record(str: String, isType: Boolean, entry: Recorded)(using Context): String =
            """ Record an entry `entry` with given String representation `str` and a
                type/term namespace identified by `isType`.
                If the entry was not yet recorded, allocate the next superscript corresponding
                to the same string in the same name space. The first recording is the string proper
                and following recordings get consecutive superscripts starting with 2.
                @return  The possibly superscripted version of `str`.
            """
            if disambi.recordOK(str):
                #println(s"recording $str, $isType, $entry")

                def followAlias(e1: Recorded): Recorded =
                    """ If `e1` is an alias of another class of the same name, return the other
                        class symbol instead. This normalization avoids recording e.g. scala.List
                        and scala.collection.immutable.List as two different types
                    """
                    match e1:
                    case (e1: Symbol) if e1.isAliasType:
                        underlying = e1.typeRef.underlyingClassRef(refinementOK = False).typeSymbol
                        if (underlying.name == e1.name): underlying else: e1.namedType.dealias.typeSymbol
                    case _: e1

                key = SeenKey(str, isType)
                existing = seen(key)
                lazy val dealiased = followAlias(entry)

                def sameSuperscript(cur: Recorded, existing: Recorded) =
                    """ All lambda parameters with the same name are given the same superscript as
                        long as their corresponding binders have the same parameter name lists.
                        This avoids spurious distinctions between parameters of mapped lambdas at
                        the risk that sometimes we cannot distinguish parameters of distinct functions
                        that have the same parameter names. See tests/neg/lambda-rename.scala for test cases.
                    """
                    (cur `eq` existing) or (cur, existing).matchWith:
                        case (cur: ParamRef, existing: ParamRef): (cur.paramName `eq` existing.paramName) and cur.binder.paramNames == existing.binder.paramNames
                        case _: False

                # The length of alts corresponds to the number of superscripts we need to print.
                var alts := existing.dropWhile(alt => not sameSuperscript(dealiased, followAlias(alt)))
                if alts.isEmpty:
                    alts := entry :: existing
                    seen(key) := alts

                suffix =
                    match alts.length:
                    case 1: ""
                    case n:
                        n.toString.map:
                            case c'0': c'⁰'
                            case c'1': c'¹'
                            case c'2': c'²'
                            case c'3': c'³'
                            case c'4': c'⁴'
                            case c'5': c'⁵'
                            case c'6': c'⁶'
                            case c'7': c'⁷'
                            case c'8': c'⁸'
                            case c'9': c'⁹'

                str + suffix
            else: str
        end record

        private def explanation(entry: AnyRef, keys: List[String])(using Context): String =
            """ Create explanation for single `Recorded` type or symbol"""
            def boundStr(bound: Type, default: ClassSymbol, cmp: String) =
                if (bound.isRef(default)): "" else: i"{cmp} {bound}"

            def boundsStr(bounds: TypeBounds): String =
                lo = boundStr(bounds.lo, defn.NothingClass, ">:")
                hi = boundStr(bounds.hi, defn.AnyClass, "<:")
                if (lo.isEmpty): hi
                else if (hi.isEmpty): lo
                else: s"{lo} and {hi}"

            def addendum(cat: String, info: Type): String =
                match info:
                case TypeBounds(lo, hi) as bounds if not (bounds =:= TypeBounds.empty) and not bounds.isErroneous:
                    if (lo `eq` hi): i" which is an alias of {lo}" else: i" with {cat} {boundsStr(bounds)}"
                case _: ""

            match entry:
            case (param: TypeParamRef):
                s"is a type variable{addendum("constraint", TypeComparer.bounds(param))}"
            case (param: TermParamRef): s"is a reference to a value parameter"
            case (sym: Symbol):
                info = if (ctx.gadt.contains(sym)): sym.info & ctx.gadt.fullBounds(sym).nn else: sym.info
                s"is a {ctx.printer.kindString(sym)}{sym.showExtendedLocation}{addendum("bounds", info)}"
            case (tp: SkolemType): s"is an unknown value of type {tp.widen.show}"
            case (ref: RootCapability):
                relation =
                    if keys.length > 1: "refer to"
                    else if List("^", "=>", "?=>").exists(keys(0).startsWith): "refers to"
                    else: "is"

                s"{relation} {ref.descr}"
        end explanation

        def explanations(using Context): String =
            """ Produce a where clause with explanations for recorded iterms."""
            def needsExplanation(entry: Recorded) =
                match entry:
                case (param: TypeParamRef): ctx.typerState.constraint.contains(param)
                case (param: ParamRef): False
                case (skolem: SkolemType): True
                case (sym: Symbol): ctx.gadt.contains(sym) and ctx.gadt.fullBounds(sym) != TypeBounds.empty
                case (ref: Capability): ref.isTerminalCapability

            val toExplain: List[(String, Recorded)] =
                seen.toList.flatMap: kvs =>
                    val res: List[(String, Recorded)] =
                        match kvs:
                        case (key, entry :: Nil): if (needsExplanation(entry)): (key.str, entry) :: Nil else: Nil
                        case (key, entries):
                            entries.traverse: alt =>
                                yield:
                                    tickedString = record(key.str, key.isType, alt)
                                    (tickedString, alt)

                    res  # help the inferencer out
                .sortBy(_._1)

            def columnar(parts: List[(String, String)]): List[String] =
                lazy val maxLen = parts.map(_._1.length).max
                parts.map: (leader, trailer) =>
                    variable = hl(leader)
                    s"{variable}{" " * (maxLen - leader.length)} {trailer}"

            # Group keys with the same Recorded entry together. We can't use groupBy here
            # since we want to maintain the order in which entries first appear in the
            #  original list.
            val toExplainGrouped: List[(Recorded, List[String])] =
                [(entry, [key for (key, e) in toExplain if e == entry]) for entry in toExplain.map(_._2).distinct]

            explainParts =
                toExplainGrouped.map((entry, keys) => (keys.mkString(" and "), explanation(entry, keys)))

            explainLines = columnar(explainParts)
            if (explainLines.isEmpty): "" else: i"where:    {explainLines}%\n          %\n"
        end explanations
    end Seen

    private class Printer(val seen: Seen, msg: Message, _ctx: Context) extends RefinedPrinter(_ctx):
        """ Printer to be used when formatting messages"""
        private def useSourceModule(sym: Symbol): Boolean =
            """ True if printer should a show source module instead of its module class"""
            sym.`is`(ModuleClass, butNot = Package) and sym.sourceModule.exists
            and not _ctx.settings.YdebugNames.value

        override def simpleNameString(sym: Symbol): String =
            if useSourceModule(sym): simpleNameString(sym.sourceModule)
            else: seen.record(super.simpleNameString(sym), sym.isType, sym)

        override def ParamRefNameString(param: ParamRef): String =
            seen.record(super.ParamRefNameString(param), param.isInstanceOf[TypeParamRef], param)

        override def toTextRef(tp: SingletonType): Text =
            match tp:
            case (tp: SkolemType): seen.record(tp.repr.toString, isType = True, tp)
            case _: super.toTextRef(tp)

        override def toTextCapability(c: Capability): Text =
            match (c, super.toTextCapability(c)):
            case (c: RootCapability, Str(s)) if seen.isActive: seen.record(s, isType = False, c)
            case (_, txt): txt

        override def toTextCapturing(parent: Type, refs: GeneralCaptureSet, boxText: Text) =
            match refs:
            case (refs: CaptureSet) if isElidableUniversal(refs) and not defn.isFunctionType(parent) and not printDebug and seen.isActive:
                boxText ~ toTextLocal(parent) ~ seen.record("^", isType = True, refs.elems.nth(0).asInstanceOf[RootCapability])
            case (refs: CaptureSet.Var) if refs.isIgnored: toText(parent)
            case _: super.toTextCapturing(parent, refs, boxText)

        override def funMiddleText(isContextual: Boolean, isPure: Boolean, refs: GeneralCaptureSet | Null): Text =
            match refs:
            case (refs: CaptureSet) if isElidableUniversal(refs) and seen.isActive:
                seen.record(
                    arrow(isContextual, isPure = False),
                    isType = True,
                    refs.elems.nth(0).asInstanceOf[RootCapability]
                )
            case _: super.funMiddleText(isContextual, isPure, refs)

        override def isElidableUniversal(refs: GeneralCaptureSet): Boolean =
            super.isElidableUniversal(refs) and (refs, msg).matchWith:
                case (refs: CaptureSet, msg: TypeMismatch): msg.notes.forall(note => (refs.elems ** note.mentions).isEmpty)
                case _: True

        override def toText(tp: Type): Text =
            if not tp.exists or tp.isErroneous: seen.nonSensical := True
            match tp:
            case (tp: TypeRef) if useSourceModule(tp.symbol): Str("object ") ~ super.toText(tp)
            case _: super.toText(tp)

        override def toText(sym: Symbol): Text =
            match sym.infoOrCompleter:
            case (_: ErrorType) | TypeAlias(_: ErrorType) | NoType: seen.nonSensical := True
            case _: ()
            super.toText(sym)
    end Printer
end Message

trait Message(open val errorId: ErrorMessageID)(using Context):
    """ A `Message` contains all semantic information necessary to easily
       comprehend what caused the message to be logged. Each message can be turned
       into a `Diagnostic` which contains the log level and can later be
       consumed by a subclass of `Reporter`. However, the error position is only
       part of `Diagnostic`, not `Message`.

       NOTE: you should not persist a message directly, because most messages take
       an implicit `Context` and these contexts weigh in at about 4mb per instance.
       Therefore, persisting these will result in a memory leak.

       Instead use the `persist` method to create an instance that does not keep a
       reference to these contexts.

       @param errorId a unique id identifying the message, this will be
                      used to reference documentation online

       Messages modify the rendering of interpolated strings in several ways:

        1. The size of the printed code is limited with a MessageLimiter. If the message
          would get too large or too deeply nested, a `...` is printed instead.
        2. References to module classes are prefixed with `object` for better recognizability.
        3. A where clause is sometimes added which contains the following additional explanations:
           - References are disambiguated: If a message contains occurrences of the same identifier
             representing different symbols, the duplicates are printed with superscripts
             and the where-clause explains where each symbol is located.
           - Uninstantiated variables are explained in the where-clause with additional
             info about their bounds.
           - Skolems are explained with additional info about their underlying type.

        Messages inheriting from the NoDisambiguation trait or returned from the
        `noDisambiguation()` method skip point (3) above. This makes sense if the
        message already explains where different occurrences of the same identifier
        are located. Examples are NamingMsgs such as double definition errors,
        overriding errors, and ambiguous implicit errors.

        We consciously made the design decision to disambiguate by default and disable
        disambiguation as an opt-in. The reason is that one usually does not consider all
        fine-grained details when writing an error message. If disambiguation is the default,
        some tests will show where clauses that look too noisy and that then can be disabled
        when needed. But if silence is the default, one usually does not realize that
        better info could be obtained by turning disambiguation on.
    """
    private val _self_ : {self} = self
    from .Message import *

    def kind: MessageKind
    " The kind of the error message, e.g. \"Syntax\" or \"Type Mismatch\".\nThis will be printed as \"\\$kind Error\", \"\\$kind Warning\", etc, on the first\nline of the message."

    #[protected]# def msg(using Context): String
    """ The `msg` contains the diagnostic message e.g:

       > expected: String
       > found:    Int

       This message will be placed underneath the position given by the enclosing
       `Diagnostic`. The message is given in raw form, with possible embedded
        <nonsensical> tags.
    """

    #[protected]# def explain(using Context): String
    """ The explanation should provide a detailed description of why the error
       occurred and use examples from the user's own code to illustrate how to
       avoid these errors. It might contain embedded <nonsensical> tags.
    """

    #[protected]# open def msgPostscript(using Context): String =
        """ What gets printed after the message proper"""
        if ctx `eq` NoContext: ""
        else:
            match ctx.printer:
            case (msgPrinter: Message.Printer):
                myIsNonSensical := msgPrinter.seen.nonSensical
                addendum = msgPrinter.seen.explanations
                msgPrinter.seen.disable()
                # Clear entries and stop futher recording so that messages containing the current
                # one don't repeat the explanations or use explanations from the msgPostscript.
                if addendum.isEmpty: "" else: "\n\n" + addendum
            case _: ""

    open def msgContext: Context = ctx
    """ The context in which this message was created"""

    open def canExplain: Boolean = explain.nonEmpty
    """ Does this message have an explanation?
        This is normally the same as `explain.nonEmpty` but can be overridden
        if we need a way to return `true` without actually calling the
        `explain` method.
    """

    private var myIsNonSensical: Boolean := False

    open def isNonSensical: Boolean =
        message
        myIsNonSensical
    """ A message is non-sensical if it contains references to internally
        generated error types. Normally we want to suppress error messages
        referring to types like this because they look weird and are normally
        follow-up errors to something that was diagnosed before.
    """

    private var disambiguate: Disambiguation := Disambiguation.All

    open def withDisambiguation(disambi: Disambiguation): {self} =
        disambiguate := disambi
        self

    open def withoutDisambiguation(): {self} = withDisambiguation(Disambiguation.`None`)

    private def inMessageContext(disambiguate: Disambiguation)(op: Context ?=> String): String =
        if ctx `eq` NoContext: op
        else:
            msgContext =
                match ctx.printer:
                case (_: Message.Printer): ctx
                case _:
                    seen = Seen(disambiguate)
                    ctx1 = ctx.fresh.setPrinterFn(Message.Printer(seen, self, _))
                    if not ctx1.property(MessageLimiter).isDefined:
                        ctx1.setProperty(MessageLimiter, ErrorMessageLimiter())
                    ctx1

            op(using msgContext)

    @threadUnsafe open lazy val message: String =
        """ The message to report. <nonsensical> tags are filtered out"""
        inMessageContext(disambiguate)(msg + msgPostscript)

    @threadUnsafe open lazy val explanation: String =
        """ The explanation to report. <nonsensical> tags are filtered out"""
        inMessageContext(disambiguate = Disambiguation.`None`)(explain)

    open def persist: Message =
        """ The implicit `Context` in messages is a large thing that we don't want
           persisted. This method gets around that by duplicating the message,
           forcing its `msg` and `explanation` vals and dropping the implicit context
           that was captured in the original message.
        """
        new Message(errorId)(using NoContext):
            val kind = _self_.kind
            private val persistedMsg = _self_.message
            private val persistedExplain = _self_.explanation
            def msg(using Context) = persistedMsg
            def explain(using Context) = persistedExplain
            override val canExplain = _self_.canExplain
            override def isNonSensical = _self_.isNonSensical

    open def append(suffix: => String): Message = mapMsg(_ + suffix)
    open def prepend(prefix: => String): Message = mapMsg(prefix + _)

    open def mapMsg(f: String => String): Message =
        new Message(errorId):
            val kind = _self_.kind
            def msg(using Context) = f(_self_.msg)
            override def msgPostscript(using Context) = _self_.msgPostscript
            def explain(using Context) = _self_.explain
            override def canExplain = _self_.canExplain

    open def appendExplanation(suffix: => String): Message =
        new Message(errorId):
            val kind = _self_.kind
            def msg(using Context) = _self_.msg
            override def msgPostscript(using Context) = _self_.msgPostscript
            def explain(using Context) = _self_.explain + suffix
            override def canExplain = True

    open def showAlways = False
    """ Override with `true` for messages that should always be shown even if their
        position overlaps another message of a different class. On the other hand
        multiple messages of the same class with overlapping positions will lead
        to only a single message of that class to be issued.
    """

    open def actions(using Context): List[CodeAction] = List.empty
    """ A list of actions attached to this message to address the issue this
       message represents.
    """

    override open def toString = msg

trait NoDisambiguation extends Message:
    """ A marker trait that suppresses generation of `where` clause for disambiguations"""
    withoutDisambiguation()

class NoExplanation(msgFn: Context ?=> String, actions: List[CodeAction] = List.empty)(using Context) extends Message(ErrorMessageID.NoExplanationID):
    """ The fallback `Message` containing no explanation and having no `kind`"""
    def msg(using Context): String = msgFn
    def explain(using Context): String = ""
    val kind: MessageKind = MessageKind.NoKind
    override def actions(using Context): List[CodeAction] = actions
    override def toString(): String = msg
    def withActions(actions: *CodeAction): NoExplanation = new NoExplanation(msgFn, actions.toList)

object NoExplanation:
    """ The extractor for `NoExplanation` can be used to check whether any error
       lacks an explanation
    """
    def unapply(m: Message): Option[Message] = if (m.explanation == ""): Some(m) else: `None`

class InferUnionWarning(tp: Type)(using Context) extends Message(ErrorMessageID.InferUnionWarningID):
    def kind: MessageKind = MessageKind.Type

    def msg(using Context): String =
        i"A type argument was inferred to be union type {tp}\n       |This may indicate a programming error.\n       |"

    def explain(using Context): String = ""
