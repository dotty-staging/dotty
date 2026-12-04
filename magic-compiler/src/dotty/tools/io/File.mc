#[                     __                                               *\
**     ________ ___   / /  ___     Scala API                            **
**    / __/ __// _ | / /  / _ |    (c) 2003-2013, LAMP/EPFL             **
**  __\ \/ /__/ __ |/ /__/ __ |    http://scala-lang.org/               **
** /____/\___/_/ |_/____/_/ | |                                         **
**                          |/                                          **
\*                                                                      ]#

# package dotty.tools.io
from java.io import File as JavaIoFile, *
from java.nio.file import Files, LinkOption, Paths
from java.nio.file.StandardOpenOption import *
from scala.io import Codec

object File:
    """''Note:  This library is considered experimental and should not be used unless you know what you are doing.''"""
    def pathSeparator: String = JavaIoFile.pathSeparator
    def separator: String = JavaIoFile.separator
    def apply(path: String)(using codec: Codec): File = apply(Paths.get(path))
    def apply(path: JPath)(using codec: Codec): File = new File(path)

open class File(jpath: JPath)(using constructorCodec: Codec) extends Path(jpath):
    """ An abstraction for files.  For character data, a Codec
        can be supplied at either creation time or when a method
        involving character data is called (with the latter taking
        precedence if supplied.) If neither is available, the value
        of scala.io.Codec.default is used.

        @author  Paul Phillips
        @since   2.8

        ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    override open def toAbsolute: File = if (isAbsolute): self else: super.toAbsolute.toFile
    override open def toDirectory: Directory = new Directory(jpath)
    override open def toFile: File = self
    override open def normalize: File = super.normalize.toFile
    override open def length: Long = super[Path].length

    override open def walkFilter(cond: Path => Boolean): Iterator[Path] =
        if (cond(self)): Iterator.single(self) else: Iterator.empty

    open def inputStream(): InputStream = Files.newInputStream(jpath)
    """ Obtains an InputStream."""

    open def outputStream(append: Boolean = False): OutputStream =
        """ Obtains a OutputStream."""
        if (append): Files.newOutputStream(jpath, CREATE, APPEND, LinkOption.NOFOLLOW_LINKS)
        else: Files.newOutputStream(jpath, CREATE, TRUNCATE_EXISTING, LinkOption.NOFOLLOW_LINKS)

    private def writer(append: Boolean, codec: Codec): OutputStreamWriter =
        """ Obtains an OutputStreamWriter wrapped around a FileOutputStream.
            This should behave like a less broken version of java.io.FileWriter,
            in that unlike the java version you can specify the encoding.
        """
        new OutputStreamWriter(outputStream(append), codec.charSet)

    open def bufferedWriter(): BufferedWriter = bufferedWriter(append = False)
    """ Wraps a BufferedWriter around the result of writer()."""

    open def bufferedWriter(append: Boolean): BufferedWriter = bufferedWriter(append, constructorCodec)

    open def bufferedWriter(append: Boolean, codec: Codec): BufferedWriter =
        new BufferedWriter(writer(append, codec))

    open def printWriter(): PrintWriter = new PrintWriter(bufferedWriter(), True)

    open def writeAll(strings: *String): Unit =
        """ Creates a new file and writes all the Strings to it."""
        out = bufferedWriter()
        try: strings.foreach(out.write(_))
        finally: out.close()
