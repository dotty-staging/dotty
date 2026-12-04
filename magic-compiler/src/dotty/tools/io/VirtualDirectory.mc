#[ NSC -- new Scala compiler
 * Copyright 2005-2013 LAMP/EPFL
]#

# package dotty.tools.io
from scala.collection import mutable
from java.io import InputStream, OutputStream

open class VirtualDirectory #[private[io]]# (open val name: String, maybeContainer: Option[VirtualDirectory] = `None`) extends AbstractFile:
    """An in-memory directory.

       @author Lex Spoon

       ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    override open def path: String =
        match maybeContainer:
        case `None`: name
        case Some(parent): parent.path + c'/' + name

    override open def container: Option[VirtualDirectory] = maybeContainer
    override open def isDirectory: Boolean = True
    override open def isVirtual: Boolean = True
    override open val lastModified: Long = System.currentTimeMillis
    override open def jpath: JPath | Null = None
    override open def input: InputStream = sys.error("directories cannot be read")
    override open def output: OutputStream = sys.error("directories cannot be written")
    private val files = mutable.Map.empty[String, AbstractFile]
    # the toList is so that the directory may continue to be
    # modified while its elements are iterated
    override open def iterator: Iterator[AbstractFile] = files.values.toList.iterator

    override open def lookupName(name: String, directory: Boolean): AbstractFile | Null =
        (files `get` name `filter` (_.isDirectory == directory)).orNull

    override open def fileNamed(name: String): AbstractFile =
        Option(lookupName(name, directory = False)) `getOrElse` local:
            newFile = new VirtualFile(s"{path}/{name}", Array.emptyByteArray)
            files(name) := newFile
            newFile

    override open def subdirectoryNamed(name: String): AbstractFile =
        Option(lookupName(name, directory = True)) `getOrElse` local:
            dir = new VirtualDirectory(name, Some(self))
            files(name) := dir
            dir
