# package dotty.tools
# package io
from java.io import InputStream, OutputStream
from java.nio.file import InvalidPathException, Paths

open class PlainDirectory(givenPath: Directory) extends PlainFile(givenPath):
    """ ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''"""
    override open val isDirectory: Boolean = True

    override open def iterator: Iterator[PlainFile] =
        givenPath.list.filter(_.exists).map(new PlainFile(_))
