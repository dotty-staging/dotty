# package dotty.tools.dotc.classpath
import java.io.File as JFile
from java.net import URI
from java.nio.file import FileSystems, Files
from .dotty.tools.dotc.classpath.PackageNameUtils import packageContains, separatePkgAndClassNames
from .dotty.tools.io import AbstractFile, PlainFile
from .FileUtils import *
from .PlainFile import toPlainFile
from scala.jdk.CollectionConverters import *
from scala.collection import mutable

private[classpath] trait DirectoryLookup[FileEntryType] extends ClassPath:
    """A trait allowing to look for classpath entries in directories. It provides common logic for
       classes handling class and source files.
       It makes use of the fact that in the case of nested directories it's easy to find a file
       when we have a name of a package.
       It abstracts over the file representation to work with both JFile and AbstractFile.
    """
    type F
    #[protected]# val dir: F
    #[protected]# def getSubDir(dirName: String): Option[F]
    #[protected]# def listChildren(dir: F, filter: Option[F => Boolean] = `None`): Iterable[F]
    #[protected]# def getName(f: F): String
    #[protected]# def toAbstractFile(f: F): AbstractFile
    #[protected]# def isPackage(f: F): Boolean
    #[protected]# def createFileEntry(file: AbstractFile): FileEntryType
    #[protected]# def isMatchingFile(f: F): Boolean

    private def getDirectory(forPackage: String): Option[F] =
        if (forPackage == ClassPath.RootPackage): Some(dir)
        else: getSubDir(PackageNameUtils.dirPathTrailingSlash(forPackage))

    override open def hasPackage(pkg: String): Boolean = getDirectory(pkg).isDefined

    override open def packages(inPackage: String): Iterable[String] =
        dirForPackage = getDirectory(inPackage)
        match dirForPackage:
        case `None`: Iterable.empty
        case Some(directory):
            listChildren(directory, Some(isPackage)).map(f => PackageNameUtils.entryName(inPackage, getName(f)))

    #[protected]# open def files(inPackage: String): Iterable[FileEntryType] =
        dirForPackage = getDirectory(inPackage)
        match dirForPackage:
        case `None`: Iterable.empty
        case Some(directory):
            listChildren(directory, Some(isMatchingFile)).map(f => createFileEntry(toAbstractFile(f)))
