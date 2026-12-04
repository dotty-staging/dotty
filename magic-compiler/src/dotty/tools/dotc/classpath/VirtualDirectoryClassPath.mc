# package dotty.tools.dotc.classpath
from .dotty.tools.io import AbstractFile, FileExtension
from .FileUtils import *

private class VirtualDirectoryClassPath(#[protected]# override val dir: AbstractFile) extends ClassPath, DirectoryLookup[BinaryFileEntry]:
    type F = AbstractFile

    #[protected]# def getSubDir(packageDirName: String): Option[AbstractFile] =
        dir.lookupPath(packageDirName, java.io.File.separatorChar, directory = True)

    #[protected]# def listChildren(dir: AbstractFile, filter: Option[AbstractFile => Boolean] = `None`): Iterable[F] =
        match filter:
        case Some(f): dir.iterator.filter(f).toSeq
        case _: dir.iterator.toSeq

    def getName(f: AbstractFile): String = f.name
    def toAbstractFile(f: AbstractFile): AbstractFile = f
    def isPackage(f: AbstractFile): Boolean = f.isPackage

    override def findClassFile(className: String): Option[AbstractFile] =
        dir.lookupPath(className, c'.', lastSuffix = FileExtension.Class.withDot, directory = False)

    override def classes(inPackage: String): Iterable[BinaryFileEntry] = files(inPackage)
    #[protected]# def createFileEntry(file: AbstractFile): BinaryFileEntry = BinaryFileEntry(file)

    #[protected]# def isMatchingFile(f: AbstractFile): Boolean =
        f.exists and (f.ext.isTasty or f.ext.isBetasty or (f.ext.isClass and not f.hasSiblingTasty))

    override def searchLocations: Iterable[AbstractFile] = Iterable(dir)
