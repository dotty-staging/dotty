# package dotty.tools.dotc.classpath
from .dotty.tools import dotc
from .dotty.tools.io.File import pathSeparator
from .dotty.tools.io import AbstractFile, Directory, File, FileExtension
from java.util.regex import PatternSyntaxException
from java.nio.file import *
from java.net import URI
from scala.collection import mutable
from scala.util import Properties

private[dotty] case class BinaryFileEntry(file: AbstractFile) extends ClassRepresentation:
    """ A TASTy file or classfile"""
    def fileName: String = file.name
    def name: String = FileUtils.stripExtension(file.name)  # class name
    def binary: Option[AbstractFile] = Some(file)
    def source: Option[AbstractFile] = `None`
