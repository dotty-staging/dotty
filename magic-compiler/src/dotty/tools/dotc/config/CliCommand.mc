# package dotty.tools.dotc
# package config
from .ScalaSettings import CommonScalaSettings
from .Settings import *
from .core.Contexts import *
from .printing import Highlighting
from .reporting import NoExplanation
from .dotty.tools.dotc.util.chaining import *
from scala.PartialFunction import cond

trait CliCommand:
    type ConcreteSettings <: CommonScalaSettings & Settings.SettingGroup
    def versionMsg: String
    def ifErrorsMsg: String

    def cmdName: String
    """ The name of the command"""

    def isHelpFlag(using settings: ConcreteSettings)(using SettingsState): Boolean
    def helpMsg(using settings: ConcreteSettings)(using SettingsState, Context): String

    private def explainAdvanced =
        "\n    |-- Notes on option parsing --\n    |Boolean settings are always false unless set.\n    |Where multiple values are accepted, they should be comma-separated.\n    |  example: -Xplugin:plugin1,plugin2\n    |<phases> means one or a comma-separated list of:\n    |  - (partial) phase names with an optional \"+\" suffix to include the next phase\n    |  - the string \"all\"\n    |  example: -Vprint:all prints all phases.\n    |  example: -Vprint:typer,mixin prints the typer and mixin phases.\n    |  example: -Ylog:erasure+ logs the erasure phase and the phase after the erasure phase.\n    |           This is useful because during the tree transform of phase X, we often\n    |           already are in phase X + 1.\n  "

    open def distill(args: Array[String], sg: Settings.SettingGroup)(ss: SettingsState = sg.defaultState): ArgsSummary =
        """ Distill arguments into summary detailing settings, errors and files to main"""
        # expand out @filename to the contents of that filename
        def expandedArguments =
            args.toList.flatMap:
                case x if x.startsWith("@"): CommandLineParser.expandArg(x)
                case x: List(x)

        sg.processArguments(expandedArguments, processAll = True, settingsState = ss)
    end distill

    #[protected]# open def availableOptionsMsg(p: Setting[?] => Boolean, shortDescription: Boolean = True, showArgFileMsg: Boolean = True)(using settings: ConcreteSettings)(using SettingsState): String =
        """ Creates a help message for a subset of options based on cond"""
        # result is (Option Name, descrption\ndefault: value\nchoices: x, y, z
        def help(s: Setting[?]): (String, String) =
            defaultValue = s.defaultValueToDisplay

            info =
                List(
                    s.deprecationMessage,
                    s.description(shortDescription),
                    if defaultValue.nonEmpty: s"Default {defaultValue}" else: "",
                    if s.legalChoices.nonEmpty: s"Choices: {s.legalChoices}" else: ""
                )

            (s.name, info.filter(_.nonEmpty).mkString("\n"))
        end help

        ss = settings.allSettings.filter(p).toList.sortBy(_.name)
        formatter = Columnator("", "", maxField = 30)
        fresh = ContextBase().initialCtx.fresh.setSettings(summon[SettingsState])
        var msg := ss.map(help)
        if showArgFileMsg:
            msg := msg.:+("@<file>", "A text file containing compiler arguments (options and source files).")
        formatter(List(msg))(using fresh)
    end availableOptionsMsg

    #[protected]# open def shortUsage: String = s"Usage: {cmdName} <options> <source files>"

    #[protected]# open def createUsageMsg(label: String, shouldExplain: Boolean, cond: Setting[?] => Boolean)(using settings: ConcreteSettings)(using SettingsState): String =
        prefix =
            List(Some(shortUsage), Some(explainAdvanced).filter(_ => shouldExplain), Some(label + " options include:")).flatten.mkString:
                "\n"

        prefix + "\n" + availableOptionsMsg(cond)

    #[protected]# open def isStandard(s: Setting[?])(using settings: ConcreteSettings)(using SettingsState): Boolean =
        not isVerbose(s) and not isWarning(s) and not isAdvanced(s) and not isPrivate(s) or s.name == "-Werror"
        or s.name == "-Wconf"

    #[protected]# open def isVerbose(s: Setting[?])(using settings: ConcreteSettings)(using SettingsState): Boolean =
        s.name.startsWith("-V") and s.name != "-V"

    #[protected]# open def isWarning(s: Setting[?])(using settings: ConcreteSettings)(using SettingsState): Boolean =
        s.name.startsWith("-W") and s.name != "-W"

    #[protected]# open def isAdvanced(s: Setting[?])(using settings: ConcreteSettings)(using SettingsState): Boolean =
        s.name.startsWith("-X") and s.name != "-X"

    #[protected]# open def isPrivate(s: Setting[?])(using settings: ConcreteSettings)(using SettingsState): Boolean =
        s.name.startsWith("-Y") and s.name != "-Y"

    #[protected]# open def isHelping(s: Setting[?])(using settings: ConcreteSettings)(using SettingsState): Boolean =
        cond(s.value):
            case (ss: List[_]): ss.contains("help")
            case (s: String): "help" == s

    #[protected]# open def usageMessage(using settings: ConcreteSettings)(using SettingsState) =
        """ Messages explaining usage and options"""
        createUsageMsg("where possible standard", shouldExplain = False, isStandard)

    #[protected]# open def vusageMessage(using settings: ConcreteSettings)(using SettingsState) =
        createUsageMsg("Possible verbose", shouldExplain = True, isVerbose)

    #[protected]# open def wusageMessage(using settings: ConcreteSettings)(using SettingsState) =
        createUsageMsg("Possible warning", shouldExplain = True, isWarning)

    #[protected]# open def xusageMessage(using settings: ConcreteSettings)(using SettingsState) =
        createUsageMsg("Possible advanced", shouldExplain = True, isAdvanced)

    #[protected]# open def yusageMessage(using settings: ConcreteSettings)(using SettingsState) =
        createUsageMsg("Possible private", shouldExplain = True, isPrivate)

    #[protected]# open def phasesMessage(using Context): String =
        """ Used for the formatted output of -Xshow-phases"""
        phases = (new Compiler).phases
        formatter = Columnator("phase name", "description", maxField = 25)
        formatter(phases.map(mega => mega.map(p => (p.phaseName, p.description))))

    open def checkUsage(summary: ArgsSummary, sourcesRequired: Boolean)(using settings: ConcreteSettings)(using SettingsState, Context): Option[List[String]] =
        """ Provide usage feedback on argument summary, assuming that all settings
            are already applied in context.
            @return  Either Some list of files passed as arguments or None if further processing should be interrupted.
        """
        # Print all warnings encountered during arguments parsing
        for warning in summary.warnings:
            val message = NoExplanation(warning)
            report.configurationWarning(message)
        if summary.errors.nonEmpty:
            summary.errors `foreach` (report.error(_))
            report.echo(ifErrorsMsg)
            `None`
        else if settings.version.value:
            report.echo(versionMsg)
            `None`
        else if isHelpFlag:
            report.echo(helpMsg)
            `None`
        else if (sourcesRequired and summary.arguments.isEmpty):
            report.echo(usageMessage)
            `None`
        else: Some(summary.arguments)

    extension [T](setting: Setting[T]) #[protected]# open def value(using ss: SettingsState): T = setting.valueIn(ss)
    extension (s: String) open def padLeft(width: Int): String = String.format(s"%{width}s", s)

    # Formatting for -help and -Vphases in two columns, handling long field1 and wrapping long field2
    open class Columnator(heading1: String, heading2: String, maxField: Int, separation: Int = 2):
        open def apply(texts: List[List[(String, String)]])(using Context): String =
            StringBuilder().tap(columnate(_, texts)).toString

        private def columnate(sb: StringBuilder, texts: List[List[(String, String)]])(using Context): Unit =
            from .Highlighting import *
            colors = Seq(Green(_), Yellow(_), Magenta(_), Cyan(_), Red(_))
            nocolor = texts.length == 1

            def color(index: Int): String => Highlight =
                if nocolor: NoColor(_) else: colors(index % colors.length)

            maxCol = ctx.settings.pageWidth.value
            field1 = maxField.min(texts.flatten.map(_._1.length).filter(_ < maxField).max)  # widest field under maxField
            field2 = if field1 + separation + maxField < maxCol: maxCol - field1 - separation else: 0  # skinny window -> terminal wrap
            separator = " " * separation
            EOL = "\n"

            def formatField1(text: String): String =
                if text.length <= field1: text.padLeft(field1) else: text + EOL + "".padLeft(field1)

            def formatField2(text: String): String =
                def loopOverField2(fld: String): List[String] =
                    if field2 == 0 or fld.length <= field2: List(fld)
                    else:
                        match fld.lastIndexOf(" ", field2):
                        case -1: List(fld)
                        case i:
                            val (prefix, rest) = fld.splitAt(i)
                            prefix :: loopOverField2(rest.trim)

                text.split("\n").toList.flatMap(loopOverField2).filter(_.nonEmpty).mkString:
                    EOL + "".padLeft(field1) + separator
            end formatField2

            def format(first: String, second: String, index: Int, colorPicker: Int => String => Highlight) =
                (sb.append(colorPicker(index)(formatField1(first)).show).append(separator).append(formatField2(second)).append(EOL): Unit)

            def fancy(first: String, second: String, index: Int) = format(first, second, index, color)
            def plain(first: String, second: String) = format(first, second, 0, _ => NoColor(_))
            if heading1.nonEmpty:
                plain(heading1, heading2)
                plain("-" * heading1.length, "-" * heading2.length)
            def emit(index: Int)(textPair: (String, String)): Unit = fancy(textPair._1, textPair._2, index)

            def group(index: Int)(body: Int => Unit): Unit =
                if not ctx.useColors: plain(s"{{", "")
                body(index)
                if not ctx.useColors: plain(s"}}", "")

            texts.zipWithIndex.foreach: (text, index) =>
                match text:
                case List(single): emit(index)(single)
                case Nil: ()
                case mega: group(index)(i => mega.foreach(emit(i)))
    end Columnator
