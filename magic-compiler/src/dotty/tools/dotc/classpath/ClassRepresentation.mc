# package dotty.tools.dotc.classpath
from .dotty.tools import dotc
from .dotty.tools.io.File import pathSeparator
from .dotty.tools.io import AbstractFile, Directory, File, FileExtension
from java.util.regex import PatternSyntaxException
from java.nio.file import *
from java.net import URI
from scala.collection import mutable
from scala.util import Properties

trait ClassRepresentation:
    def fileName: String
    def name: String
    def binary: Option[AbstractFile]
    def source: Option[AbstractFile]
