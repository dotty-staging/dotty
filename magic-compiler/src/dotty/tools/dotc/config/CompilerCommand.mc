# package dotty.tools.dotc
# package config
from .ScalaSettings import ScalaSettings
from .Settings import *
from .core.Contexts import *

abstract class CompilerCommand extends CliCommand:
    type ConcreteSettings = ScalaSettings

    def helpMsg(using settings: ConcreteSettings)(using SettingsState, Context): String =
        match settings.allSettings.find(isHelping):
        case Some(s): availableOptionsMsg(_ == s, shortDescription = False, showArgFileMsg = False)
        case _:
            if (settings.help.value): usageMessage
            else if (settings.Vhelp.value): vusageMessage
            else if (settings.Whelp.value): wusageMessage
            else if (settings.Xhelp.value): xusageMessage
            else if (settings.Yhelp.value): yusageMessage
            else if (settings.showPlugins.value): ctx.base.pluginDescriptions
            else if (settings.XshowPhases.value): phasesMessage
            else: ""

    def isHelpFlag(using settings: ConcreteSettings)(using SettingsState): Boolean =
        from .settings import *
        flags = Set(help, Vhelp, Whelp, Xhelp, Yhelp, showPlugins, XshowPhases)
        # Check `isHelping` first so that `:help` is detected before we call `_.value` where it would fail if the setting is not a Boolean
        allSettings.exists(isHelping) or flags.exists(_.value)
