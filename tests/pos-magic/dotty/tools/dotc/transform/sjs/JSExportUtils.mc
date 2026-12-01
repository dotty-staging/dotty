# package dotty.tools.dotc
# package transform
# package sjs
from .core import *
from .NameKinds import DefaultGetterName
from .Names import *

object JSExportUtils:
    """ Utilities for JS exports handling."""
    private inline val ExportPrefix = "$js$exported$"
    private inline val MethodExportPrefix = ExportPrefix + "meth$"
    private inline val PropExportPrefix = ExportPrefix + "prop$"

    def makeExportName(jsName: String, isProp: Boolean): TermName =
        """ Creates a name for an export specification."""
        prefix = if (isProp): PropExportPrefix else: MethodExportPrefix
        termName(prefix + jsName)

    def isExportName(name: Name): Boolean =
        """ Is this symbol an export forwarder?"""
        name.startsWith(ExportPrefix) and not name.`is`(DefaultGetterName)

    def exportNameInfo(name: Name): (String, Boolean) =
        """ Retrieves the originally assigned jsName of this export and whether it is a property."""
        nameString = name.toString()
        if (nameString.startsWith(MethodExportPrefix)):
            (nameString.substring(MethodExportPrefix.length), False)
        else if (nameString.startsWith(PropExportPrefix)):
            (nameString.substring(PropExportPrefix.length), True)
        else: raise new IllegalArgumentException(s"non-exported name passed to jsExportInfo: {name}")
