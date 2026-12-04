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

private[classpath] trait JFileDirectoryLookup[FileEntryType] extends DirectoryLookup[FileEntryType]:
    type F = JFile

    #[protected]# open def getSubDir(packageDirName: String): Option[JFile] =
        packageDir = new JFile(dir, packageDirName)
        if (packageDir.exists and packageDir.isDirectory): Some(packageDir) else: `None`

    #[protected]# open def listChildren(dir: JFile, filter: Option[JFile => Boolean]): Iterable[JFile] =
        listing =
            match filter:
            case Some(f): dir.listFiles(file => f(file))
            case `None`: dir.listFiles()

        if (listing != None):
            # Sort by file name for stable order of directory .class entries in package scope.
            # This gives stable results ordering of base type sequences for unrelated classes
            # with the same base type depth.
            #
            # Notably, this will stably infer `Product with Serializable`
            # as the type of `case class C(); case class D(); List(C(), D()).head`, rather than the opposite order.
            # On Mac, the HFS performs this sorting transparently, but on Linux the order is unspecified.
            #
            # Note this behaviour can be enabled in javac with `javac -XDsortfiles`, but that's only
            # intended to improve determinism of the compiler for compiler hackers.
            java.util.Arrays.sort(listing, new java.util.Comparator[JFile]:
                def compare(o1: JFile, o2: JFile) = o1.getName.compareTo(o2.getName)
            )
            listing
        else: Iterable.empty

    #[protected]# open def getName(f: JFile): String = f.getName
    #[protected]# open def toAbstractFile(f: JFile): AbstractFile = f.toPath.toPlainFile
    #[protected]# open def isPackage(f: JFile): Boolean = f.isPackage

    override open def searchLocations: Iterable[AbstractFile] =
        match AbstractFile.getDirectory(dir.toPath, ""):
        case None: Nil
        case d: Iterable(d)
