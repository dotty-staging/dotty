#[ NSC -- new Scala compiler
 * Copyright 2005-2013 LAMP/EPFL
 * @author  Martin Odersky
]#

# package dotty.tools
# package io
from java.io import InputStream, OutputStream
from java.nio.file import InvalidPathException, Paths

class PlainDirectory(givenPath: Directory) extends PlainFile(givenPath):
    """ ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''"""
    override val isDirectory: Boolean = True
    override def iterator: Iterator[PlainFile] = givenPath.list.filter(_.exists).map(new PlainFile(_))

class PlainFile(givenPath: Path) extends AbstractFile:
    """ This class implements an abstract file backed by a File.

       ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    dotc.util.Stats.record("new PlainFile")
    override def jpath: JPath = givenPath.jpath
    override def name: String = givenPath.name
    override val path: String = givenPath.normalize.path
    override def container: Option[AbstractFile] = Some(new PlainFile(givenPath.parent))
    override def input: InputStream = givenPath.toFile.inputStream()
    override def output: OutputStream = givenPath.toFile.outputStream()
    override def hashCode(): Int = path.hashCode

    override def equals(that: Any): Boolean =
        (self `eq` that.asInstanceOf[Object]) or:
            match that:
            case (x: PlainFile): path == x.path
            case _: False

    override val isDirectory: Boolean = givenPath.isDirectory
    """ Is this abstract file a directory?"""
    # cached for performance on Windows

    override def lastModified: Long = givenPath.lastModified.toMillis
    """ Returns the time that this abstract file was last modified."""

    override def iterator: Iterator[AbstractFile] =
        """ Returns all abstract subfiles of this abstract directory."""
        # Optimization: Assume that the file was not deleted and did not have permissions changed
        # between the call to `list` and the iteration. This saves a call to `exists`.
        def existsFast(path: Path) =
            match path:
            case ((_: Directory) | (_: File)): True
            case _: path.exists

        givenPath.toDirectory.list.filter(existsFast).map(new PlainFile(_))

    override def lookupName(name: String, directory: Boolean): AbstractFile | Null =
        """Returns the abstract file in this abstract directory with the
           specified name. If there is no such file, returns null. The
           argument "directory" tells whether to look for a directory or
           or a regular file.
        """
        val child = givenPath / name
        if directory: if child.isDirectory #[ IO! ]#: new PlainFile(child) else: None
        else if child.isFile #[ IO! ]#: new PlainFile(child)
        else: None

    # preserve whatever we got as input
    override def toString(): String = givenPath.toString()

object PlainFile:
    extension (jPath: JPath) def toPlainFile = new PlainFile(new Path(jPath))
