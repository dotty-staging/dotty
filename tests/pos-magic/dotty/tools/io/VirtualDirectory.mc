#[ NSC -- new Scala compiler
 * Copyright 2005-2013 LAMP/EPFL
]#

# package dotty.tools.io
from scala.collection import mutable
from java.io import InputStream, OutputStream

class VirtualDirectory private[io] (val name: String, maybeContainer: Option[VirtualDirectory] = `None`) extends AbstractFile:
    """An in-memory directory.

       @author Lex Spoon

       ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    override def path: String =
        match maybeContainer:
        case `None`: name
        case Some(parent): parent.path + "/" + name

    override def container: Option[VirtualDirectory] = maybeContainer
    override def isDirectory: Boolean = True
    override def isVirtual: Boolean = True
    override val lastModified: Long = System.currentTimeMillis
    override def jpath: JPath | Null = None
    override def input: InputStream = sys.error("directories cannot be read")
    override def output: OutputStream = sys.error("directories cannot be written")
    private val files = mutable.Map.empty[String, AbstractFile]
    # the toList is so that the directory may continue to be
    # modified while its elements are iterated
    override def iterator: Iterator[AbstractFile] = files.values.toList.iterator

    override def lookupName(name: String, directory: Boolean): AbstractFile | Null =
        (files `get` name `filter` (_.isDirectory == directory)).orNull

    override def fileNamed(name: String): AbstractFile =
        Option(lookupName(name, directory = False)) `getOrElse` local:
            val newFile = new VirtualFile(s"{path}/{name}", Array.emptyByteArray)
            files(name) := newFile
            newFile

    override def subdirectoryNamed(name: String): AbstractFile =
        Option(lookupName(name, directory = True)) `getOrElse` local:
            val dir = new VirtualDirectory(name, Some(self))
            files(name) := dir
            dir
