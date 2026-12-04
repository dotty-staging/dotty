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

private[classpath] open class DirectorySourcePath(#[protected]# override open val dir: JFile) extends JFileDirectoryLookup[SourceFileEntry]:
    #[protected]# open def createFileEntry(file: AbstractFile): SourceFileEntry = SourceFileEntry(file)
    #[protected]# open def isMatchingFile(f: JFile): Boolean = endsSourceExtension(f.getName)
    override open def sources(inPackage: String): Iterable[SourceFileEntry] = files(inPackage)
