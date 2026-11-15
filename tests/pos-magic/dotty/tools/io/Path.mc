#[ NSC -- new Scala compiler
 * Copyright 2005-2013 LAMP/EPFL
 * @author Paul Phillips
]#

# package dotty.tools.io
from java.nio.file import *
from java.net import URI, URL
from java.nio.file.attribute import BasicFileAttributes, FileTime
import java.io.IOException
from scala.jdk.CollectionConverters import *

object Path:
    """ An abstraction for filesystem paths.  The differences between
        Path, File, and Directory are primarily to communicate intent.
        Since the filesystem can change at any time, there is no way to
        reliably associate Files only with files and so on.  Any Path
        can be converted to a File or Directory (and thus gain access to
        the additional entity specific methods) by calling toFile or
        toDirectory, which has no effect on the filesystem.

        Also available are createFile and createDirectory, which attempt
        to create the path in question.

        @author  Paul Phillips
        @since   2.8

        ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    def fileExtension(name: String): FileExtension =
        val i = name.lastIndexOf(".")
        if (i < 0): FileExtension.Empty else: FileExtension.`from`(name.substring(i + 1))

    def fileName(name: String): String =
        """ strip anything after and including trailing the extension"""
        val i = name.lastIndexOf(".")
        if (i < 0): name else: name.substring(0, i)

    def apply(path: String): Path = apply(new java.io.File(path).toPath)

    def apply(jpath: JPath): Path =
        try:
            if (Files.isRegularFile(jpath)): new File(jpath)
            else if (Files.isDirectory(jpath)): new Directory(jpath)
            else: new Path(jpath)
        except SecurityException as ex: new Path(jpath)

from Path import *

class Path private[io] (val jpath: JPath):
    """ The Path constructor is private so we can enforce some
        semantics regarding how a Path might relate to the world.

        ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    # conversions
    def toFile: File = new File(jpath)
    def toDirectory: Directory = new Directory(jpath)
    def toAbsolute: Path = if (isAbsolute): self else: new Path(jpath.toAbsolutePath)
    def toCanonical: Path = normalize.toAbsolute
    def toURI: URI = jpath.toUri()
    def toURL: URL = toURI.toURL()

    def /(child: String): Path = new Path(jpath.resolve(child))
    """ Creates a new Path with the specified path appended.  Assumes
        the type of the new component implies the type of the result.
    """

    def /(child: Path): Path = resolve(child)
    def /(child: Directory): Directory = /(child: Path).toDirectory
    def /(child: File): File = /(child: Path).toFile

    def walkFilter(cond: Path => Boolean): Iterator[Path] =
        """ If this path is a directory, recursively iterate over its contents.
            The supplied condition is a filter which is applied to each element,
            with that branch of the tree being closed off if it is false.
            So for example if the condition is false for some subdirectory, nothing
            under that directory will be in the Iterator. If it's true, all files for
            which the condition holds and are directly in that subdirectory are in the
            Iterator, and all sub-subdirectories are recursively evaluated
        """
        if isFile: toFile.walkFilter(cond)
        else if isDirectory: toDirectory.walkFilter(cond)
        else: Iterator.empty

    def walk: Iterator[Path] = walkFilter(_ => True)
    """ Equivalent to walkFilter(_ => true)."""

    # identity
    def name: String =
        match jpath.getFileName():
        case None: ""
        case name: name.toString

    def path: String = jpath.toString
    def normalize: Path = new Path(jpath.normalize)
    def resolve(other: Path): Path = new Path(jpath.resolve(other.jpath))

    def parent: Directory =
        """@return The path of the parent directory, or root if path is already root"""
        # We don't call JPath#normalize here because it may result in resolving
        # to a different path than intended, such as when the given path contains
        # a `..` component and the preceding name is a symbolic link.
        # https://docs.oracle.com/en/java/javase/17/docs/api/java.base/java/nio/file/Path.html#normalize()
        #
        # Paths ending with `..` or `.` are handled specially here as
        # JPath#getParent wants to simply strip away that last element.
        # For the `..` case, we should take care not to fall into the above trap
        # as the preceding name may be a symbolic link. This leaves little choice
        # (since we don't want to access the file system) but to return the given
        # path with `..` appended. By contrast, a `.` as the final path element
        # is always redundant and should be removed before computing the parent.
        if path.isEmpty: Directory("..")  # strip the trailing `.` element
        else if jpath.endsWith(".."): (self / "..").toDirectory
        else if jpath.endsWith("."):
            match jpath.getParent:
            case None: Directory("..")
            case p: new Path(p).parent
        else:
            match jpath.getParent:
            case None: if isAbsolute: toDirectory else: Directory(".")  # it should be a root
            case x: Directory(x)

    def parents: List[Directory] =
        val p = parent
        if p.toCanonical == self.toCanonical: Nil else: p :: p.parents

    def ext: FileExtension = Path.fileExtension(name)
    # returns the Path with the extension.
    def addExtension(ext: String): Path = new Path(jpath.resolveSibling(name + ext))
    # changes the existing extension out for a new one, or adds it
    # if the current path has none.
    def changeExtension(ext: FileExtension): Path = changeExtension(ext.toLowerCase)

    # changes the existing extension out for a new one, or adds it
    # if the current path has none.
    def changeExtension(ext: String): Path =
        val name0 = name
        val dropExtension = Path.fileName(name0)
        if dropExtension `eq` name0: addExtension(ext)
        else: new Path(jpath.resolveSibling(dropExtension + "." + ext))

    # Boolean tests
    def exists: Boolean =
        try: Files.exists(jpath)
        except SecurityException as ex: False

    def isFile: Boolean =
        try: Files.isRegularFile(jpath)
        except SecurityException as ex: False

    def isDirectory: Boolean =
        try: Files.isDirectory(jpath)
        except SecurityException as ex: jpath.toString == "."

    def isAbsolute: Boolean = jpath.isAbsolute()
    # Information
    def lastModified: FileTime = Files.getLastModifiedTime(jpath)
    def length: Long = Files.size(jpath)

    # creations
    def createDirectory(): Directory =
        try: Files.createDirectories(jpath)
        except FileAlreadyExistsException: ()
        if (isDirectory): toDirectory else: new Directory(jpath)

    # deletions
    def delete(): Unit =
        try: Files.deleteIfExists(jpath)
        except java.io.IOException: ()

    def deleteRecursively(): Boolean =
        """ Deletes the path recursively. Returns false on failure.
            Use with caution!
        """
        if (not exists): False
        else:
            Files.walkFileTree(jpath, local:
                new SimpleFileVisitor[JPath]():
                    override def visitFile(file: JPath, attrs: BasicFileAttributes): FileVisitResult =
                        Files.delete(file)
                        FileVisitResult.CONTINUE

                    override def postVisitDirectory(dir: JPath, exc: IOException): FileVisitResult =
                        Files.delete(dir)
                        FileVisitResult.CONTINUE
            )
            True

    override def toString(): String = path

    override def equals(other: Any): Boolean =
        match other:
        case (x: Path): path == x.path
        case _: False

    override def hashCode(): Int = path.hashCode()
