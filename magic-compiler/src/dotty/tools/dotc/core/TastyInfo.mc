# package dotty.tools.dotc.core
from .dotty.tools.io import AbstractFile
from .dotty.tools.tasty import TastyVersion

case class TastyInfo(version: TastyVersion, attributes: tasty.Attributes)
""" Information about the TASTy of a class symbol.

    @param version     The TASTy version (major, minor, experimental)
    @param attributes  Attributes of in the TASTy attributes section
"""
