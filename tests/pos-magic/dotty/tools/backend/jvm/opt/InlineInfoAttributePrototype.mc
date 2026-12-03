# package dotty.tools
# package backend.jvm
# package opt
from .OptimizerWarning import UnknownScalaInlineInfoVersion
from scala.collection import mutable
from .org.objectweb.asm import *

object InlineInfoAttributePrototype extends InlineInfoAttribute(InlineInfo(isEffectivelyFinal = False, sam = `None`, methodInfos = collection.SortedMap(), warning = `None`, isAccessible = False))
"""In order to instruct the ASM framework to deserialize the attribute, we need
   to pass a prototype instance when running the class reader.
"""
