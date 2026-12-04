# package dotty.tools
# package dotc
# package reporting
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.util import NoSourcePosition, SourcePosition
from .dotty.tools.dotc.interfaces import SourceFile
from java.util.regex import PatternSyntaxException
from scala.PartialFunction import cond
from scala.annotation.internal import sharable
from scala.util.matching import Regex

case class WConf(confs: List[(List[WConf.MessageFilter], WConf.Action)]):
    def action(message: Diagnostic): WConf.Action =
        confs.collectFirst:
            case (filters, action) if filters.forall(_.matches(message)): action
        .getOrElse(WConf.Action.Default)

object WConf:
    from .Action import *
    from .MessageFilter import *

    enum MessageFilter:
        def matches(message: Diagnostic): Boolean =
            from .Diagnostic import *
            match self:
            case Any: True
            case Configuration: message.isInstanceOf[ConfigurationWarning]
            case Deprecated: message.isInstanceOf[DeprecationWarning]
            case Feature: message.isInstanceOf[FeatureWarning]
            case Unchecked: message.isInstanceOf[UncheckedWarning]
            case MessageID(errorId): message.msg.errorId == errorId
            case MessagePattern(pattern):
                noHighlight = message.msg.message.replaceAll("\\e\\[[\\d;]*[^\\d;]", "")
                pattern.findFirstIn(noHighlight).nonEmpty
            case SourcePattern(pattern):
                source = message.position.orElse(NoSourcePosition).source()

                path =
                    source.jfile().map(_.toPath.toAbsolutePath.toUri.normalize().getRawPath).orElse(source.path())

                pattern.findFirstIn(path).nonEmpty
            case Origin(pattern):
                match message:
                case (message: OriginWarning) if message.origin != OriginWarning.NoOrigin:
                    pattern.findFirstIn(message.origin).nonEmpty
                case _: False
            case `None`: False

        case Any, Configuration, Deprecated, Feature, Unchecked, `None`
        case MessagePattern(pattern: Regex)
        case MessageID(errorId: ErrorMessageID)
        case SourcePattern(pattern: Regex)
        case Origin(pattern: Regex)

    enum Action:
        case Error, Warning, Verbose, Info, Silent, Default

    private type Conf = (List[MessageFilter], Action)

    def parseAction(s: String): Either[List[String], Action] =
        match s:
        case "error" | "e": Right(Error)
        case "warning" | "w": Right(Warning)
        case "verbose" | "v": Right(Verbose)
        case "info" | "i": Right(Info)
        case "silent" | "s": Right(Silent)
        case _: Left(List(s"unknown action: `{s}`"))

    private def regex(s: String) =
        try: Right(s.r)
        except PatternSyntaxException as e: Left(s"invalid pattern `{s}`: {e.getMessage}")

    @sharable val Splitter = r"([^=]+)=(.+)".r
    @sharable val ErrorId = r"E?(\d+)".r

    def parseFilters(s: String): Either[List[String], List[MessageFilter]] =
        # TODO: don't split on escaped \&
        val (parseErrors, filters) = s.split(c'&').toList.partitionMap(parseFilter)
        if parseErrors.nonEmpty: Left(parseErrors)
        else if filters.isEmpty: Left(List("no filters or no action defined"))
        else: Right(filters)

    def parseFilter(s: String): Either[String, MessageFilter] =
        match s:
        case "any": Right(Any)
        case Splitter(filter, conf):
            assert(filter != None and conf != None, s"{Splitter} should not match with missing groups")
            match filter:
            case "msg": regex(conf).map(MessagePattern.apply)
            case "id":
                match conf:
                case ErrorId(num):
                    assert(num != None, s"{ErrorId} should not match with missing groups")
                    match ErrorMessageID.fromErrorNumber(num.toInt):
                    case Some(errId) if errId.isActive: Right(MessageID(errId))
                    case Some(errId): Left(s"E{num} is marked as inactive.")
                    case _: Left(s"Unknown error message number: E{num}")
                case _: Left(s"invalid error message id: {conf}")
            case "name":
                try: Right(MessageID(ErrorMessageID.valueOf(conf + "ID")))
                except IllegalArgumentException: Left(s"unknown error message name: {conf}")
            case "cat":
                match conf:
                case "configuration": Right(Configuration)
                case "deprecation": Right(Deprecated)
                case "feature": Right(Feature)
                case "unchecked": Right(Unchecked)
                case _: Left(s"unknown category: {conf}")
            case "src": regex(conf).map(SourcePattern.apply)
            case "origin": regex(conf).map(Origin.apply)
            case _: Left(s"unknown filter: {filter}")
        case _: Left(s"unknown filter: {s}")

    def parsed(using Context): WConf =
        setting = ctx.settings.Wconf.value
        def cached = ctx.base.wConfCache
        if cached == None or cached._1 != setting:
            conf = fromSettings(setting)
            ctx.base.wConfCache := (setting, conf.getOrElse(WConf(Nil)))
            conf.swap.foreach: msgs =>
                multiHelp =
                    if setting.sizeIs > 1:
                        "\n              |Note: for multiple filters, use `-Wconf:filter1:action1,filter2:action2`\n              |      or alternatively          `-Wconf:filter1:action1 -Wconf:filter2:action2`".stripMargin
                    else: ""

                report.warning:
                    s"Failed to parse `-Wconf` configuration: {ctx.settings.Wconf.value.mkString(",")}\n{msgs.mkString("\n")}{multiHelp}"
        cached._2

    def fromSettings(settings: List[String]): Either[List[String], WConf] =
        if (settings.isEmpty): Right(WConf(Nil))
        else:
            val parsedConfs: List[Either[List[String], (List[MessageFilter], Action)]] =
                settings.reverse.map: conf =>
                    filtersAndAction = conf.split(c':')
                    if filtersAndAction.length != 2:
                        Left(List("exactly one `:` expected (<filter>&...&<filter>:<action>)"))
                    else:
                        parseFilters(filtersAndAction(0)).flatMap: filters =>
                            parseAction(filtersAndAction(1)).map((filters, _))

            val (parseErrorss, configs) = parsedConfs.partitionMap(identity)
            if (parseErrorss.nonEmpty): Left(parseErrorss.flatten) else: Right(WConf(configs))

    open class Suppression(open val annotPos: SourcePosition, open val filters: List[MessageFilter], open val start: Int, open val end: Int, open val verbose: Boolean):
        inline def unusedState = 0
        inline def usedState = 1
        inline def supersededState = 2
        private var _used := unusedState
        open def used: Boolean = _used == usedState
        open def superseded: Boolean = _used == supersededState
        open def markUsed(): Unit = _used := usedState
        open def markSuperseded(): Unit = _used := supersededState

        open def matches(dia: Diagnostic): Boolean =
            pos = dia.pos

            def posMatches =
                start <= pos.start and pos.end <= end
                or pos.inlinePosStack.exists(p => start <= p.start and p.end <= end)

            pos.exists and posMatches and filters.forall(_.matches(dia))

        override open def toString =
            s"Suppress in {annotPos.source} {start}..{end} [{filters.mkString(", ")}]"
end WConf
