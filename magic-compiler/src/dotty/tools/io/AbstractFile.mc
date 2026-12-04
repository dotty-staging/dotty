#[ NSC -- new Scala compiler
 * Copyright 2005-2013 LAMP/EPFL
 * @author  Martin Odersky
]#

# package dotty.tools.io
from .ZipArchive import FileZipArchive
from java.io import IOException, InputStream, OutputStream, BufferedOutputStream, ByteArrayOutputStream
from java.nio.file import FileAlreadyExistsException, Files, Paths

object AbstractFile:
    """An abstraction over files for use in the reflection/compiler libraries.

       ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''

       @author Philippe Altherr
       @version 1.0, 23/03/2004
    """
    def getFile(path: String): AbstractFile | Null = getFile(File(path))

    def getDirectory(path: String, jarVersion: String): AbstractFile | Null =
        getDirectory(Directory(path), jarVersion)

    def getFile(path: JPath): AbstractFile | Null = getFile(File(path))

    def getDirectory(path: JPath, jarVersion: String): AbstractFile | Null =
        getDirectory(Directory(path), jarVersion)

    private def getFile(path: Path): AbstractFile | Null =
        """If the specified File exists and is a regular file, returns an
           abstract regular file backed by it. Otherwise, returns `null`.
        """
        if (path.isFile): new PlainFile(path) else: None

    private def getDirectory(path: Path, jarVersion: String): AbstractFile | Null =
        """If the specified File exists and is either a directory or a
           readable zip or jar archive, returns an abstract directory
           backed by it. Otherwise, returns `null`.
        """
        if (path.isDirectory): new PlainFile(path)
        else if (path.isFile and path.ext.isJarOrZip): new FileZipArchive(path.jpath, jarVersion)
        else: None

abstract class AbstractFile extends dotty.tools.dotc.interfaces.AbstractFile:
    """<p>
         This class and its children serve to unify handling of files and
         directories. These files and directories may or may not have some
         real counterpart within the file system. For example, some file
         handles reference files within a zip archive or virtual ones
         that exist only in memory.
       </p>
       <p>
         Every abstract file has a path (i.e. a full name) and a name
         (i.e. a short name) and may be backed by some real File. There are
         two different kinds of abstract files: regular files and
         directories. Regular files may be read and have a last modification
         time. Directories may list their content and look for subfiles with
         a specified name or path and of a specified kind.
       </p>

       ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    def name: String
    """ Returns the name of this abstract file."""

    def path: String
    """ Returns the path of this abstract file."""

    open def ext: FileExtension = Path.fileExtension(name)
    """ Returns the extension of this abstract file."""

    open def container: Option[AbstractFile] = `None`
    """ Returns the containing directory of this abstract file, if any"""

    open def enclosing: Option[AbstractFile] = `None`
    """ Gets the file that encloses this file, such as an archive, if this file is enclosed."""

    open def file: JFile | Null =
        """ Returns the underlying File if any and null otherwise."""
        try:
            jpath = self.jpath
            if (jpath == None): None else: jpath.toFile
        except UnsupportedOperationException: None

    open def jfile: java.util.Optional[JFile] =
        """ Adapts `file` to the `dotty.tools.dotc.interfaces.AbstractFile` interface"""
        java.util.Optional.ofNullable(file)

    def jpath: JPath | Null
    """ Returns the underlying Path if any and null otherwise."""

    open def exists: Boolean =
        """ Does this abstract file denote an existing file?"""
        (jpath `eq` None) or Files.exists(jpath)

    def isDirectory: Boolean
    """ Is this abstract file a directory?"""

    open def isVirtual: Boolean = False
    """ Does this abstract file correspond to something on-disk?"""

    def lastModified: Long
    """ Returns the time that this abstract file was last modified."""

    def input: InputStream
    """ returns an input stream so the file can be read"""

    def output: OutputStream
    """ Returns an output stream for writing the file"""

    @throws(classOf[IOException]) def toByteArray: Array[Byte] =
        """ Returns contents of file (if applicable) in a byte array."""
        val `is` = input
        try: `is`.readAllBytes()
        finally: `is`.close()

    def iterator: Iterator[AbstractFile]
    """ Returns all abstract subfiles of this abstract directory."""

    def deepIterator: Iterator[AbstractFile] =
        """ Returns all subfiles of all subdirectories of this abstract directory, including itself."""
        if isDirectory: iterator.flatMap(_.deepIterator) else: Iterator.single(self)

    def lookupPath(path: String, separator: Char, lastSuffix: String = "", directory: Boolean = False): Option[AbstractFile] =
        """Splits the given path using the given separator char, and finds the corresponding file through subdirectories.
           Optionally adds the given suffix to the last component.
           This is intended to make it easy to find files in formats such as "java/lang/Object" or "java.lang.Object".
        """
        var file: AbstractFile := self
        var idx := 0
        var nextStepIdx := -1
        while:
            nextStepIdx := path.indexOf(separator, idx)
            nextStepIdx != -1
        :
            match file.lookupName(path.substring(idx, nextStepIdx), directory = True):
            case None: return `None`
            case f:
                file := f
                idx := nextStepIdx + 1
        Option(file.lookupName(path.substring(idx) + lastSuffix, directory = directory))
    end lookupPath

    def lookupName(name: String, directory: Boolean): AbstractFile | Null
    """ Returns the abstract file in this abstract directory with the specified
        name. If there is no such file, returns `null`. The argument
        `directory` tells whether to look for a directory or
        a regular file.
    """

    def resolveSibling(name: String): AbstractFile | Null =
        """ Returns the sibling abstract file in the parent of this abstract file or directory.
            If there is no such file, returns `null`.
        """
        container.map(_.lookupName(name, directory = False)).orNull

    def resolveSiblingWithExtension(`extension`: FileExtension): AbstractFile | Null =
        resolveSibling(Path.fileName(name) + "." + `extension`)

    private def fileOrSubdirectoryNamed(name: String, isDir: Boolean): AbstractFile =
        match lookupName(name, isDir):
        case None:
            jpath = self.jpath.nn
            # the optional exception may be thrown for symlinks, notably /tmp on macOS.
            # isDirectory tests for existing directory. The default behavior is hypothetical isDirectory(jpath, FOLLOW_LINKS).
            try: Files.createDirectories(jpath)
            except FileAlreadyExistsException as _ex_ :
                match _ex_ :
                case (_: FileAlreadyExistsException) if Files.isDirectory(jpath): ()
                case _: raise
            # a race condition in creating the entry after the failed lookup may throw
            path = jpath.resolve(name)
            try: if (isDir): Files.createDirectory(path) else: Files.createFile(path)
            except FileAlreadyExistsException: ()
            new PlainFile(new File(path))
        case lookup: lookup

    open def fileNamed(name: String): AbstractFile =
        """Get the file in this directory with the given name,
           creating an empty file if it does not already exist.
        """
        assert(isDirectory, "Tried to find '%s' in '%s' but it is not a directory".format(name, path))
        fileOrSubdirectoryNamed(name, isDir = False)

    open def subdirectoryNamed(name: String): AbstractFile =
        """Get the subdirectory with a given name, creating it if it
           does not already exist.
        """
        assert(isDirectory, "Tried to find '%s' in '%s' but it is not a directory".format(name, path))
        fileOrSubdirectoryNamed(name, isDir = True)

    #[protected]# open def unsupported(): Nothing = unsupported(None)

    #[protected]# open def unsupported(msg: String | Null): Nothing =
        raise new UnsupportedOperationException(msg)

    override open def toString(): String = path
    """ Returns the path of this abstract file."""
