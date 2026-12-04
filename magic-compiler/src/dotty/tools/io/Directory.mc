#[                     __                                               *\
**     ________ ___   / /  ___     Scala API                            **
**    / __/ __// _ | / /  / _ |    (c) 2003-2013, LAMP/EPFL             **
**  __\ \/ /__/ __ |/ /__/ __ |    http://scala-lang.org/               **
** /____/\___/_/ |_/____/_/ | |                                         **
**                          |/                                          **
\*                                                                      ]#

# package dotty.tools.io
from java.nio.file import Files, Paths

object Directory:
    """''Note:  This library is considered experimental and should not be used unless you know what you are doing.''"""
    def inTempDirectory[T](fn: Directory => T): T =
        temp = Directory(Files.createTempDirectory("temp"))
        try: fn(temp)
        finally: temp.deleteRecursively()

    def apply(path: String): Directory = apply(Paths.get(path))
    def apply(path: JPath): Directory = new Directory(path)

open class Directory(jpath: JPath) extends Path(jpath):
    """ An abstraction for directories.

        @author  Paul Phillips
        @since   2.8

        ''Note:  This is library is considered experimental and should not be used unless you know what you are doing.''
    """
    override open def toAbsolute: Directory = if (isAbsolute): self else: super.toAbsolute.toDirectory
    override open def toDirectory: Directory = self
    override open def toFile: File = new File(jpath)
    override open def normalize: Directory = super.normalize.toDirectory

    open def list: Iterator[Path] =
        """ An iterator over the contents of this directory."""
        if (isDirectory):
            fileStream = Files.list(jpath)
            files = fileStream.toArray(size => new Array[JPath](size))
            fileStream.close()
            files.iterator.map(Path.apply)
        else: Iterator.empty

    open def dirs: Iterator[Directory] =
        list.collect:
            case (x: Directory): x

    open def files: Iterator[File] =
        list.collect:
            case (x: File): x

    override open def walkFilter(cond: Path => Boolean): Iterator[Path] =
        list.filter(cond).flatMap(_.walkFilter(cond))
