# package dotty.tools
# package dotc
# package reporting
from .messages import TypeMismatchMsg
from .dotty.tools.dotc.config.Settings import Setting
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.interfaces.Diagnostic import ERROR, INFO, WARNING
from .dotty.tools.dotc.util import NoSourcePosition, SourcePosition
from .dotty.tools.dotc.util.SourcePosition import inlinePosStack
from .dotty.tools.dotc.util.chaining import *
from java.util import Collections, Optional, List as JList
from scala.jdk.CollectionConverters import *
from .core.Decorators import toMessage

object Diagnostic:
    private[tools] class LoadingFailure #[private]# (val message: Message)
    """ A context-independent description of a failed symbol load.
        Linked roots invalidated by the same load share one instance so a reporter can
        suppress duplicate diagnostics.
    """

    private[tools] object LoadingFailure:
        def apply(message: Message): LoadingFailure = new LoadingFailure(message.persist)

    private[tools] class LoadingError(val failure: LoadingFailure) extends Error(failure.message, NoSourcePosition)
    """ An error whose `failure` identifies a failed symbol load."""

    val inlinedCodeMessage: String = "Inlined code originated here."
    """ Message attached to each inline call-site exposed as related information (scalameta/metals#3214).
        The clickable location is carried by `position()`; the text only has to explain why the
        location is relevant, so it is phrased independently of direction.
    """

    case class RelatedInformation(pos: SourcePosition, message: String) extends interfaces.DiagnosticRelatedInformation:
        """ A concrete related-information entry carrying both the (concrete) `pos` and its `message`.
            It is the single source from which both the public `interfaces.DiagnosticRelatedInformation`
            view and the sbt-bridge `xsbti` view are derived, so the two cannot diverge. The concrete
            `pos` lets the bridge reuse its `positionOf` helper without downcasting `interfaces.SourcePosition`.
        """
        override def position: interfaces.SourcePosition = pos

    def shouldExplain(dia: Diagnostic)(using Context): Boolean =
        ctx.settings.explain.value and dia.msg.canExplain
        or ctx.settings.explainTypes.value and dia.msg.isInstanceOf[TypeMismatchMsg]

    # keep old explain-types behavior for backwards compatibility and cross-compilation

    # `Diagnostics to be consumed by `Reporter` ---------------------- //
    open class Error(msg: Message, pos: SourcePosition) extends Diagnostic(msg, pos, ERROR)

    def Error(msg: Message, pos: SourcePosition): Error =
        """ An error with message `msg`, which is replaced by its Magic-specific version
            if `pos` is in a Magic source.
        """
        msg1 =
            if pos.source.ext.isMagic:
                match magic.reportingOverlay.messages.byID.get(msg.errorId):
                case Some(msgFn): msgFn(msg)
                case `None`: msg
            else: msg

        new Error(msg1, pos)

    def Error(str: => String, pos: SourcePosition): Error = new Error(str.toMessage, pos)

    class StickyError(msg: Message, pos: SourcePosition) extends Error(msg, pos)
    """ A sticky error is an error that should not be hidden by backtracking and
        trying some alternative path. Typically, errors issued after catching
        a TypeError exception are sticky.
    """

    trait OriginWarning(val origin: String):
        """ A Warning with an origin. The semantics of `origin` depend on the warning.
            For example, an unused import warning has an origin that specifies the unused selector.
            The origin of a deprecation is the deprecated element.
        """
        val self: Warning
        private val _self_ : {self} = self

    object OriginWarning:
        val NoOrigin = "..."

    class LintWarning(msg: Message, pos: SourcePosition, origin: String = OriginWarning.NoOrigin) extends Warning(msg, pos), OriginWarning(origin)
    """ Lints are likely to be filtered. Provide extra axes for filtering by `-Wconf`."""

    class Warning(msg: Message, pos: SourcePosition) extends Diagnostic(msg, pos, WARNING):
        def toError: Error = Error(msg, pos).tap(e => if isVerbose: e.setVerbose())
        def toInfo: Info = Info(msg, pos).tap(e => if isVerbose: e.setVerbose())
        def isSummarizedConditional(using Context): Boolean = False

    open class Info(msg: Message, pos: SourcePosition) extends Diagnostic(msg, pos, INFO)

    object Info:
        def apply(msg: Message, pos: SourcePosition): Info = new Info(msg, pos)
        def apply(str: => String, pos: SourcePosition): Info = new Info(str.toMessage, pos)

    abstract class ConditionalWarning(msg: Message, pos: SourcePosition) extends Warning(msg, pos):
        def enablingOption(using Context): Setting[Boolean]
        override def isSummarizedConditional(using Context): Boolean = not enablingOption.value

    class FeatureWarning(msg: Message, pos: SourcePosition) extends ConditionalWarning(msg, pos):
        def enablingOption(using Context): Setting[Boolean] = ctx.settings.feature

    class UncheckedWarning(msg: Message, pos: SourcePosition) extends ConditionalWarning(msg, pos):
        def enablingOption(using Context): Setting[Boolean] = ctx.settings.unchecked

    class DeprecationWarning(msg: Message, pos: SourcePosition, origin: String) extends ConditionalWarning(msg, pos), OriginWarning(origin):
        def enablingOption(using Context): Setting[Boolean] = ctx.settings.deprecation

    class ConfigurationWarning(msg: Message, pos: SourcePosition) extends ConditionalWarning(msg, pos):
        def enablingOption(using Context): Setting[Boolean] = ConfigurationWarning.setting
        override def isSummarizedConditional(using Context): Boolean = False

    object ConfigurationWarning:
        private val setting = Setting.internal("-configuration", value = True)

    class MigrationWarning(msg: Message, pos: SourcePosition) extends Warning(msg, pos)
    open class OptimizerWarning(msg: Message, site: String, #[ TODO: show this ]# pos: SourcePosition) extends Warning(msg, pos)

class Diagnostic(open val msg: Message, open val pos: SourcePosition, open val level: Int) extends interfaces.Diagnostic:
    private var verbose: Boolean := False
    def isVerbose: Boolean = verbose

    def setVerbose(): {self} =
        verbose := True
        self

    override def position: Optional[interfaces.SourcePosition] =
        if (pos.exists and pos.source.exists): Optional.of(pos) else: Optional.empty()

    override def message: String = msg.message.replaceAll("\u001b\\[[;\\d]*m", "")

    def relatedInformation: List[Diagnostic.RelatedInformation] =
        """ Structured related information for this diagnostic (scalameta/metals#3214). Currently the
            chain of inline call-sites surrounding the reported position: the filtering mirrors
            `MessageRendering.messageAndPos`, so the list matches the rendered "Inline stack trace" and
            does not duplicate the primary underline (`pos.nonInlined`). This is the single concrete source
            from which both `diagnosticRelatedInformation` and the sbt-bridge `xsbti` view are derived.
        """
        outermost = pos.outermost
        pos.inlinePosStack.filterNot(outermost.contains(_)).filter(_.exists).map: p =>
            Diagnostic.RelatedInformation(p, Diagnostic.inlinedCodeMessage)

    override def diagnosticRelatedInformation: JList[interfaces.DiagnosticRelatedInformation] =
        """ The structured related information surfaced through the public compiler interface, so tooling
            can offer one clickable entry per related location (scalameta/metals#3214).
        """
        val infos: List[interfaces.DiagnosticRelatedInformation] = relatedInformation
        infos.asJava

    override open def toString: String = s"{getClass} at {pos} L{pos.line + 1}: {message}"
end Diagnostic
