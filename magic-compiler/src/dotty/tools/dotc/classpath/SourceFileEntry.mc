# package dotty.tools.dotc.classpath
from .dotty.tools import dotc
from .dotty.tools.io.File import pathSeparator
from .dotty.tools.io import AbstractFile, Directory, File, FileExtension
from java.util.regex import PatternSyntaxException
from java.nio.file import *
from java.net import URI
from scala.collection import mutable
from scala.util import Properties

private[dotty] case class SourceFileEntry(file: AbstractFile) extends ClassRepresentation:
    def fileName: String = file.name
    def name: String = FileUtils.stripSourceExtension(file.name)
    def binary: Option[AbstractFile] = `None`
    def source: Option[AbstractFile] = Some(file)
