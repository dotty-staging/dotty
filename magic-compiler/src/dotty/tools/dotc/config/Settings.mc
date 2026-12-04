# package dotty.tools.dotc
# package config
from .ScalaSettings import ScalaSettingCategories
from .ScalaVersion import NoScalaVersion
from .core.Contexts import *
from .dotty.tools.io import AbstractFile, Directory, JarArchive, PlainDirectory
from .annotation import tailrec
from .annotation.internal import unshared
from .collection import mutable
from .mutable import ArrayBuffer
from .reflect import ClassTag
from scala.util import Success, Failure
from .config.Settings.Setting import ChoiceWithHelp
from .util.chaining import *

object Settings:
    private val BooleanTag: ClassTag[Boolean] = ClassTag.Boolean
    private val IntTag: ClassTag[Int] = ClassTag.Int
    private val StringTag: ClassTag[String] = ClassTag(classOf[String])
    private val ListTag: ClassTag[List[?]] = ClassTag(classOf[List[?]])
    private val VersionTag: ClassTag[ScalaVersion] = ClassTag(classOf[ScalaVersion])
    private val FileContainerTag: ClassTag[AbstractFile] = ClassTag(classOf[AbstractFile])

    private val OptionalFileContainerTag: ClassTag[Option[AbstractFile]] =
        ClassTag(classOf[Option[AbstractFile]])

    trait SettingCategory:
        def prefixLetter: String

    open class SettingsState(initialValues: Seq[Any], initialChanged: Set[Int] = Set.empty):
        private val values = ArrayBuffer(*initialValues)
        private val changed: mutable.Set[Int] = initialChanged.to(mutable.Set)
        private var _wasRead: Boolean := False
        override open def toString: String = s"SettingsState(values: {values.toList})"

        open def value(idx: Int): Any =
            _wasRead := True
            values(idx)

        open def wasChanged(idx: Int): Boolean = changed.contains(idx)

        open def update(idx: Int, x: Any): SettingsState =
            if (_wasRead): SettingsState(values.toSeq, changed.toSet).update(idx, x)
            else:
                values(idx) := x
                changed.add(idx)
                self

        open def reinitializedCopy(): SettingsState = SettingsState(values.toSeq, changed.toSet)
    end SettingsState

    case class ArgsSummary(sstate: SettingsState, arguments: List[String], errors: List[String], warnings: List[String])

    extension (summary: ArgsSummary):
        def fail(msg: String, arguments: List[String]): ArgsSummary =
            """ Error and update arguments"""
            summary.copy(arguments = arguments, errors = summary.errors :+ msg)

        def fail(msg: String): ArgsSummary =
            """ Error without updating arguments"""
            summary.copy(errors = summary.errors :+ msg)

        def warn(msg: String, arguments: List[String]): ArgsSummary =
            """ Warn and update arguments"""
            summary.copy(arguments = arguments, warnings = summary.warnings :+ msg)

        def warn(msg: String): ArgsSummary =
            """ Warn without updating arguments"""
            summary.copy(warnings = summary.warnings :+ msg)

        def updated(sstate: SettingsState, arguments: List[String]): ArgsSummary =
            """ Update state and shift arguments"""
            summary.copy(sstate = sstate, arguments = arguments)

        def shifted(arguments: List[String]): ArgsSummary =
            """ Only shift arguments"""
            summary.copy(arguments = arguments)

        def deprecated(msg: String, altArgs: List[String], args: List[String]): ArgsSummary =
            """ Warn and skip, prepending the alternative arguments as substitution."""
            summary.copy(arguments = altArgs ++ args, warnings = summary.warnings :+ msg)

    @unshared private val settingCharacters = "[a-zA-Z0-9_\\-]*".r

    private def validateSettingString(name: String): Unit =
        assert(settingCharacters.matches(name), s"Setting string {name} contains invalid characters")

    private val validTags =
        List(BooleanTag, IntTag, StringTag, ListTag, VersionTag, FileContainerTag, OptionalFileContainerTag)

    private def validateSettingTag(ct: ClassTag[?]): Unit =
        assert(validTags.contains(ct), s"Unsupported option value {ct}")

    type SettingDependencies = List[(Setting[?], Any)]
    """ List of setting-value pairs that are required for another setting to be valid.
       For example, `s = Setting(..., depends = List(YprofileEnabled -> true))`
       means that `s` requires `YprofileEnabled` to be set to `true`.
    """

    into case class SettingAlias(name: String, deprecation: Option[Deprecation])

    object SettingAlias:
        witness val given_Conversion_String_SettingAlias: Conversion[String, SettingAlias] =
            new SettingAlias(_, `None`)

        def apply(name: String): SettingAlias = new SettingAlias(name, `None`)

        def apply(name: String, deprecation: Deprecation): SettingAlias =
            new SettingAlias(name, Some(deprecation))

    # kept only for -Xkind-projector option compatibility

    # accept legacy choices (for example, valid in Scala 2 but no longer supported)
    open class Setting[T] #[private[Settings]]# (category: SettingCategory, open val name: String, description: String, private[Settings] val default: T, helpArg: String = "", choices: Option[Seq[?]] = `None`, prefix: Option[String] = `None`, aliases: List[SettingAlias] = Nil, depends: SettingDependencies = Nil, ignoreInvalidArgs: Boolean = False, preferPrevious: Boolean = False, deprecation: Option[Deprecation] = `None`, legacyArgs: Boolean = False, legacyChoices: Option[Seq[?]] = `None`)(private val idx: Int)(using ct: ClassTag[T]):
        validateSettingString(prefix.getOrElse(name))
        for alias in aliases:
            validateSettingString(alias.name)

            msg =
                "An alias is only \"replaced by\" its primary setting; its deprecation can have only a custom message."

            for dep in alias.deprecation: assert(dep.replacedBy.isEmpty, msg)
        assert(
            name.startsWith(s"-{category.prefixLetter}"),
            s"Setting {name} does not start with category -{category}"
        )
        assert(
            legacyArgs or not choices.exists(_.contains("")),
            s"Empty string is not supported as a choice for setting {name}"
        )
        validateSettingTag(ct)
        # Without the following assertion, it would be easy to mistakenly try to pass a file to a setting that ignores invalid args.
        # Example: -opt Main.scala would be interpreted as -opt:Main.scala, and the source file would be ignored.
        assert(
            not (ct == ListTag and ignoreInvalidArgs),
            s"Ignoring invalid args is not supported for multivalue settings: {name}"
        )
        open val allFullNames: List[String] = s"{name}" :: s"-{name}" :: aliases.map(_.name)
        open def valueIn(state: SettingsState): T = state.value(idx).asInstanceOf[T]

        open def updateIn(state: SettingsState, x: Any): SettingsState =
            match x:
            case "help" | (_: T): state.update(idx, x)  # always ok to store "help" because we'll exit after printing help text
            case _: raise IllegalArgumentException(s"found: {x} of type {x.getClass.getName}, required: {ct}")

        # For now, skip the default values that do not make sense for the end user, such as 'false' for the version command.
        open def defaultValueToDisplay: String =
            match default:
            case (n: Int): n.toString
            case (s: String): s
            case _: ""

        open def isDefaultIn(state: SettingsState): Boolean = valueIn(state) == default
        private def acceptsNoArg: Boolean = ct == BooleanTag or choices.exists(_.contains(""))

        open def legalChoices: String =
            match choices:
            case Some(xs) if xs.isEmpty: ""
            case Some(r: Range): s"{r.head}..{r.last}"
            case Some(xs): xs.mkString(", ")
            case `None`: ""

        open def description(short: Boolean): String =
            if short: description.linesIterator.next() else: description

        open def deprecationMessage: String =
            deprecation.map(d => s"Option deprecated.\n{d.msg}").getOrElse("")

        open def checkDependencies(state: ArgsSummary): ArgsSummary =
            depends.foldLeft(state): (s, dep) =>
                val (depSetting, reqValue) = dep
                if (depSetting.valueIn(s.sstate) == reqValue): s
                else: s.fail(s"incomplete option {name} (requires {depSetting.name})")

        open def tryToSet(state0: ArgsSummary): ArgsSummary =
            """ Updates the state from the next arg if this setting is applicable."""
            inline def state(using ArgsSummary) = summon[ArgsSummary]
            inline def sstate(using ArgsSummary) = state.sstate
            inline def changed(using ArgsSummary) = sstate.wasChanged(idx)
            val arg :: args = (state0.arguments: @unchecked)  # there must be an arg

            def update(value: => Any, altArg: String, args: List[String])(using ArgsSummary): ArgsSummary =
                """ Updates the value in state.

                    If this option is deprecated, add a warning.
                    If the option is `replacedBy` another option, instead of applying the value,
                    add the reconstructed arg to be applied subsequently.

                    @param value will be evaluated at most once for side effects
                    @param altArg alt string to apply with alt setting if this setting is deprecated
                    @param args remaining arguments to process
                    @return updated argument state
                """
                def checkDeprecatedAlias()(using ArgsSummary) =
                    name = arg.takeWhile(_ != c':')
                    aliases.find(alt => alt.name == name and alt.deprecation.isDefined).map:
                        case SettingAlias(alt, dep):
                            msg =
                                dep.collect:
                                    case dep if dep.msg.nonEmpty: dep.msg
                                .getOrElse(s"use {self.name} instead")

                            state.warn(s"Option {alt} is a deprecated alias: {msg}", args)
                    .getOrElse(state)

                def doUpdate(using ArgsSummary) =
                    match deprecation:
                    case Some(Deprecation(msg, Some(replacedBy))):
                        deprecatedMsg = s"Option {name} is deprecated: {msg}"
                        altArg1 = if altArg.isEmpty: List(replacedBy) else: List(s"{replacedBy}:{altArg}")
                        state.deprecated(deprecatedMsg, altArg1, args)  # retry with reconstructed arg
                    case Some(Deprecation(msg, _)):  # allow but warn
                        state.updated(updateIn(sstate, value), args).warn(s"Option {name} is deprecated: {msg}")
                    case `None`: state.updated(updateIn(sstate, value), args)

                doUpdate(using checkDeprecatedAlias())
            end update

            def setBoolean(argValue: String, args: List[String])(using ArgsSummary) =
                def checkAndSet(v: Boolean) =
                    dubious = changed and v != valueIn(sstate).asInstanceOf[Boolean]
                    if dubious:
                        if preferPrevious: state.warn(s"Ignoring conflicting value for Boolean flag {name}", args)
                        else: update(v, argValue, args).warn(s"Conflicting value for Boolean flag {name}")
                    else: update(v, argValue, args)

                if argValue.isEmpty or argValue.equalsIgnoreCase("true"): checkAndSet(True)
                else if argValue.equalsIgnoreCase("false"): checkAndSet(False)
                else: state.fail(s"{argValue} is not a valid choice for Boolean flag {name}", args)

            def setString(argValue: String, args: List[String])(using ArgsSummary) =
                match choices:
                case Some(choices) if not choices.contains(argValue):
                    state.fail(
                        s"{argValue} is not a valid choice for {name}.\nExpected a {helpArg}.\nAvailable choices: {choices.mkString(", ")}",
                        args
                    )
                case _:
                    if changed and argValue != valueIn(sstate).asInstanceOf[String]:
                        update(argValue, argValue, args).warn(s"Option {name} was updated")
                    else: update(argValue, argValue, args)

            def setInt(argValue: String, args: List[String])(using ArgsSummary) =
                argValue.toIntOption.map: intValue =>
                    match choices:
                    case Some(r: Range) if intValue < r.head or r.last < intValue:
                        state.fail(s"{argValue} is out of legal range {r.head}..{r.last} for {name}", args)
                    case Some(choices) if not choices.contains(intValue):
                        state.fail(
                            s"{argValue} is not a valid choice for {name}.\nExpected a {helpArg}.\nAvailable choices: {choices.mkString(", ")}",
                            args
                        )
                    case _:
                        dubious = changed and intValue != valueIn(sstate).asInstanceOf[Int]
                        updated = update(intValue, argValue, args)
                        if dubious: updated.warn(s"Option {name} was updated") else: updated
                .getOrElse(state.fail(s"{argValue} is not an integer argument for {name}", args))

            def setFileContainer(arg: String, args: List[String], optional: Boolean)(using ArgsSummary) =
                path = Directory(arg)
                isJar = path.ext.isJar
                if not isJar and not path.isDirectory:
                    state.fail(s"'{arg}' does not exist or is not a " + helpArg, args)
                else:
                    #[ Side effect, do not change this method to evaluate eagerly ]#
                    def file = if (isJar): JarArchive.create(path) else: new PlainDirectory(path)
                    def fullFile = if optional: Some(file) else: file
                    dubious = changed and fullFile != valueIn(sstate)
                    updated = update(fullFile, arg, args)
                    if dubious: updated.warn(s"Option {name} was updated") else: updated

            # argRest is the remainder of -foo:bar if any. This setting will receive a value from argRest or args.head.
            # useArg means use argRest even if empty.
            def doSet(argRest: String, useArg: Boolean)(using ArgsSummary): ArgsSummary =
                def missingArg =
                    msg = s"missing argument for option {name}"
                    if ignoreInvalidArgs: state.warn(s"{msg}, the tag was ignored", args) else: state.fail(msg, args)

                # `-option:v` or `-option v`
                val (arg1, args1) =
                    if acceptsNoArg: (argRest, args)
                    else:
                        argInArgRest = useArg or argRest.nonEmpty or legacyArgs
                        useNextArg = not argInArgRest and args.nonEmpty and (ct == IntTag or not args.head.startsWith("-"))
                        if argInArgRest: (argRest, args)
                        else if useNextArg: (args.head, args.tail)
                        else: return missingArg
                if arg1 == "help": update(arg1, arg1, args1)
                else if ct == BooleanTag: setBoolean(arg1, args1)
                else if preferPrevious and changed:
                    if ignoreInvalidArgs: state.shifted(args1)
                    else: state.warn(s"Ignoring update of option {name}", args1)
                else:
                    match ct:
                    case ListTag: setMultivalue(arg1, args1)
                    case StringTag: setString(arg1, args1)
                    case FileContainerTag: setFileContainer(arg1, args1, optional = False)
                    case OptionalFileContainerTag: setFileContainer(arg1, args1, optional = True)
                    case IntTag: setInt(arg1, args1)
                    case VersionTag: setVersion(arg1, args1)
                    case _: state.fail(s"unknown {ct}", args1)
            end doSet

            def setVersion(arg: String, args: List[String])(using ArgsSummary) =
                match ScalaVersion.parse(arg):
                case Success(v): update(v, arg, args)
                case Failure(e): state.fail(e.getMessage, args)

            def setMultivalue(arg: String, args: List[String])(using ArgsSummary) =
                split = arg.split(",").toList

                def setOrUpdate(actual: List[String]) =
                    updated =
                        if changed:
                            current = valueIn(sstate).asInstanceOf[List[String]]
                            current ++ actual
                        else: actual

                    update(updated, arg, args)

                def invalidChoices(invalid: List[String]) =
                    msg = s"invalid choice(s) for {name}: {invalid.mkString(",")}"
                    if ignoreInvalidArgs: state.warn(s"{msg}, the tag was ignored", args) else: state.fail(msg, args)

                match choices:
                case Some(choices):
                    match split.partition(choices.contains):
                    case (_, Nil): setOrUpdate(split)
                    case (valid, invalid):
                        match legacyChoices:
                        case Some(legacyChoices):
                            match invalid.filterNot(legacyChoices.contains):
                            case Nil: setOrUpdate(valid)  # silently ignore legacy choices
                            case invalid: invalidChoices(invalid)
                        case none: invalidChoices(invalid)
                case none: setOrUpdate(split)
            end setMultivalue

            def matches: Boolean =
                name = arg.takeWhile(_ != c':')
                allFullNames.contains(name) or prefix.exists(arg.startsWith)

            if matches:
                witness val given_ArgsSummary: ArgsSummary = state0
                match deprecation:
                case _:
                    match prefix:
                    case Some(prefix):
                        value = arg.drop(prefix.length)
                        if value.isEmpty: state.warn(s"Option {name} requires a suffix: {arg}", args)
                        else: doSet(value, useArg = True)
                    case none:
                        split = arg.split(":", 2)
                        if split.length == 1: doSet("", useArg = False) else: doSet(split(1), useArg = True)
            else: state0
        end tryToSet

        override open def hashCode(): Int = idx

        override open def equals(obj: Any): Boolean =
            match obj:
            case (s: Setting[_]): s.idx == idx
            case _: False
    end Setting

    object Setting:
        extension [T](setting: Setting[T]):
            def value(using Context): T = setting.valueIn(ctx.settingsState)
            def valueSetByUser(using Context): Option[T] = Option.when(setting.wasSetByUser)(setting.value)
            def isDefault(using Context): Boolean = setting.isDefaultIn(ctx.settingsState)
            def wasSetByUser(using Context): Boolean = ctx.settingsState.wasChanged(setting.idx)

        case class ChoiceWithHelp[T](name: T, description: String):
            """A choice with help description.

               NOTE : `equals` and `toString` have special behaviors
            """
            override def equals(x: Any): Boolean =
                match x:
                case (s: String): s == name.toString()
                case _: False

            override def toString(): String =
                s"\n- {name}{if description.isEmpty(): "" else: s" :\n\t{description.replace("\n", "\n\t")}"}"

        from .ScalaSettingCategories import RootSetting

        def internal[T: ClassTag](name: String, value: T): Setting[T] =
            Setting(RootSetting, name, "internal", default = value)(-1)
    end Setting

    case class Deprecation(msg: String, replacedBy: Option[String] = `None`)
    "Class used for deprecating purposes.\nIt contains all necessary information to deprecate given option.\nScala Settings are considered deprecated when this object is present at their creation site.\n\n@param msg           deprecation message that will be displayed in following format: s\"Option \\$name is deprecated: \\$msg\"\n@param replacedBy    option that is substituting current option"

    object Deprecation:
        def apply(): Deprecation = Deprecation(msg = "", replacedBy = `None`)

        def renamed(replacement: String) =
            Some(Deprecation(s"Use {replacement} instead.", Some(replacement)))

        def removed(removedVersion: Option[String] = `None`) =
            msg = removedVersion.map(" in " + _).getOrElse(".")
            Some(Deprecation(s"Scheduled for removal{msg}", `None`))

    open class SettingGroup:
        @unshared private val _allSettings = new ArrayBuffer[Setting[?]]
        open def allSettings: Seq[Setting[?]] = _allSettings.toSeq
        open def defaultState: SettingsState = new SettingsState(allSettings `map` (_.default))

        open def userSetSettings(state: SettingsState): Seq[Setting[?]] =
            allSettings `filterNot` (_.isDefaultIn(state))

        private def checkDependencies(state: ArgsSummary): ArgsSummary =
            userSetSettings(state.sstate).foldLeft(state)((st, s) => s.checkDependencies(st))

        @tailrec def processArguments(state: ArgsSummary, processAll: Boolean, skipped: List[String]): ArgsSummary =
            """ Iterates over the arguments applying them to settings where applicable.
                Then verifies setting dependencies are met.

                This takes a boolean indicating whether to keep
                processing if an argument is seen which is not a command line option.
                This is an expedience for the moment so that you can say

                  scalac -d /tmp foo.scala -optimise

                while also allowing

                  scala Program opt opt

                to get their arguments.
            """
            match state.arguments:
            case Nil: checkDependencies(state.shifted(skipped))
            case "--" :: args: checkDependencies(state.shifted(skipped ++ args))
            case arg :: args if arg.startsWith("-"):
                # find a setting to consume the next arg
                @tailrec def loop(settings: List[Setting[?]]): ArgsSummary =
                    match settings:
                    case setting :: settings:
                        state1 = setting.tryToSet(state)
                        if state1 `ne` state: state1 else: loop(settings)
                    case Nil: state.warn(s"bad option '{arg}' was ignored", args)

                processArguments(loop(allSettings.toList), processAll, skipped)
            case arg :: args:
                if processAll: processArguments(state.shifted(args), processAll, skipped :+ arg) else: state

        open def processArguments(arguments: List[String], processAll: Boolean, settingsState: SettingsState = defaultState): ArgsSummary =
            processArguments(
                ArgsSummary(settingsState, arguments, errors = Nil, warnings = Nil),
                processAll,
                skipped = Nil
            )

        private def publish[T](settingf: Int => Setting[T]): Setting[T] =
            setting = settingf(_allSettings.length)
            _allSettings += setting
            setting

        private def prependName(name: String): String =
            assert(not name.startsWith("-"), s"Setting {name} cannot start with -")
            "-" + name

        #[protected]# open def BooleanSetting(category: SettingCategory, name: String, descr: String, initialValue: Boolean = False, aliases: List[SettingAlias] = Nil, preferPrevious: Boolean = False, deprecation: Option[Deprecation] = `None`, ignoreInvalidArgs: Boolean = False): Setting[Boolean] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    initialValue,
                    aliases = aliases,
                    preferPrevious = preferPrevious,
                    deprecation = deprecation,
                    ignoreInvalidArgs = ignoreInvalidArgs
                )

        #[protected]# open def StringSetting(category: SettingCategory, name: String, helpArg: String, descr: String, default: String, aliases: List[SettingAlias] = Nil, deprecation: Option[Deprecation] = `None`, depends: SettingDependencies = Nil): Setting[String] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    helpArg,
                    aliases = aliases,
                    deprecation = deprecation,
                    depends = depends
                )

        #[protected]# open def ChoiceSetting(category: SettingCategory, name: String, helpArg: String, descr: String, choices: List[String], default: String, aliases: List[SettingAlias] = Nil, legacyArgs: Boolean = False, deprecation: Option[Deprecation] = `None`): Setting[String] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    helpArg,
                    Some(choices),
                    aliases = aliases,
                    legacyArgs = legacyArgs,
                    deprecation = deprecation
                )

        #[protected]# open def MultiChoiceSetting(category: SettingCategory, name: String, helpArg: String, descr: String, choices: List[String], default: List[String] = Nil, legacyChoices: List[String] = Nil, aliases: List[SettingAlias] = Nil, deprecation: Option[Deprecation] = `None`): Setting[List[String]] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    helpArg,
                    Some(choices),
                    legacyChoices = Some(legacyChoices),
                    aliases = aliases,
                    deprecation = deprecation
                )

        #[protected]# open def MultiChoiceHelpSetting(category: SettingCategory, name: String, helpArg: String, descr: String, choices: List[ChoiceWithHelp[String]], default: List[ChoiceWithHelp[String]], legacyChoices: List[String] = Nil, aliases: List[SettingAlias] = Nil, deprecation: Option[Deprecation] = `None`): Setting[List[ChoiceWithHelp[String]]] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    helpArg,
                    Some(choices),
                    legacyChoices = Some(legacyChoices),
                    aliases = aliases,
                    deprecation = deprecation
                )

        #[protected]# open def IntSetting(category: SettingCategory, name: String, descr: String, default: Int, aliases: List[SettingAlias] = Nil, deprecation: Option[Deprecation] = `None`): Setting[Int] =
            publish:
                Setting(category, prependName(name), descr, default, aliases = aliases, deprecation = deprecation)

        #[protected]# open def IntChoiceSetting(category: SettingCategory, name: String, helpArg: String, descr: String, choices: Seq[Int], default: Int, deprecation: Option[Deprecation] = `None`): Setting[Int] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    helpArg,
                    choices = Some(choices),
                    deprecation = deprecation
                )

        #[protected]# open def MultiStringSetting(category: SettingCategory, name: String, helpArg: String, descr: String, default: List[String] = Nil, aliases: List[SettingAlias] = Nil, deprecation: Option[Deprecation] = `None`): Setting[List[String]] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    helpArg,
                    aliases = aliases,
                    deprecation = deprecation
                )

        #[protected]# open def FileContainerSetting(category: SettingCategory, name: String, allowsJar: Boolean, descr: String, default: AbstractFile, aliases: List[SettingAlias] = Nil, preferPrevious: Boolean = False, deprecation: Option[Deprecation] = `None`, ignoreInvalidArgs: Boolean = False): Setting[AbstractFile] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    if allowsJar: "directory or .jar file" else: "directory",
                    aliases = aliases,
                    preferPrevious = preferPrevious,
                    deprecation = deprecation,
                    ignoreInvalidArgs = ignoreInvalidArgs
                )

        #[protected]# open def OptionalFileContainerSetting(category: SettingCategory, name: String, allowsJar: Boolean, descr: String, aliases: List[SettingAlias] = Nil, preferPrevious: Boolean = False, deprecation: Option[Deprecation] = `None`, ignoreInvalidArgs: Boolean = False): Setting[Option[AbstractFile]] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    `None`,
                    if allowsJar: "directory or .jar file" else: "directory",
                    aliases = aliases,
                    preferPrevious = preferPrevious,
                    deprecation = deprecation,
                    ignoreInvalidArgs = ignoreInvalidArgs
                )

        #[protected]# open def PathSetting(category: SettingCategory, name: String, descr: String, default: String, aliases: List[SettingAlias] = Nil, deprecation: Option[Deprecation] = `None`): Setting[String] =
            publish:
                Setting(category, prependName(name), descr, default, aliases = aliases, deprecation = deprecation)

        #[protected]# open def PhasesSetting(category: SettingCategory, name: String, descr: String, default: String = "", aliases: List[SettingAlias] = Nil, deprecation: Option[Deprecation] = `None`, depends: SettingDependencies = Nil): Setting[List[String]] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    if (default.isEmpty): Nil else: List(default),
                    aliases = aliases,
                    deprecation = deprecation,
                    depends = depends
                )

        #[protected]# open def PrefixSetting(category: SettingCategory, name0: String, descr: String, deprecation: Option[Deprecation] = `None`): Setting[List[String]] =
            name = prependName(name0)
            prefix = name.takeWhile(_ != c'<')
            publish:
                Setting(category, name, descr, List.empty[String], prefix = Some(prefix), deprecation = deprecation)

        #[protected]# open def VersionSetting(category: SettingCategory, name: String, descr: String, default: ScalaVersion = NoScalaVersion, legacyArgs: Boolean = False, deprecation: Option[Deprecation] = `None`): Setting[ScalaVersion] =
            publish:
                Setting(
                    category,
                    prependName(name),
                    descr,
                    default,
                    legacyArgs = legacyArgs,
                    deprecation = deprecation
                )
    end SettingGroup
end Settings
