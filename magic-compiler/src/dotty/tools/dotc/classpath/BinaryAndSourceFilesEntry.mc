# package dotty.tools.dotc.classpath
from .dotty.tools import dotc
from .dotty.tools.io.File import pathSeparator
from .dotty.tools.io import AbstractFile, Directory, File, FileExtension
from java.util.regex import PatternSyntaxException
from java.nio.file import *
from java.net import URI
from scala.collection import mutable
from scala.util import Properties

private[dotty] case class BinaryAndSourceFilesEntry(binaryEntry: BinaryFileEntry, sourceEntry: SourceFileEntry) extends ClassRepresentation:
    """ A class that exists both as a classfile/TASTy and as a source file."""
    def fileName: String = binaryEntry.fileName
    def name: String = binaryEntry.name
    def binary: Option[AbstractFile] = binaryEntry.binary
    def source: Option[AbstractFile] = sourceEntry.source
