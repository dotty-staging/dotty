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

private[classpath] class CtSymClassPath(ctSym: java.nio.file.Path, release: Int) extends ClassPath:
    "Implementation `ClassPath` based on the \\$JAVA_HOME/lib/ct.sym backing http://openjdk.java.net/jeps/247"
    from java.nio.file import Path
    from java.nio.file import *
    private val fileSystem: FileSystem = FileSystems.newFileSystem(ctSym, None: ClassLoader | Null)
    private val root: Path = fileSystem.getRootDirectories.iterator.next
    private val roots = Files.newDirectoryStream(root).iterator.asScala.toList

    # http://mail.openjdk.java.net/pipermail/compiler-dev/2018-March/011737.html
    private def codeFor(major: Int): String =
        if (major < 10): major.toString else: (c'A' + (major - 10)).toChar.toString

    private val releaseCode: String = codeFor(release)

    private def fileNameMatchesRelease(fileName: String) =
        not fileName.contains("-") and fileName.contains(releaseCode)
    # exclude `9-modules`

    private val rootsForRelease: List[Path] =
        roots.filter(root => fileNameMatchesRelease(root.getFileName.toString))

    # e.g. "java.lang" -> Seq(/876/java/lang, /87/java/lang, /8/java/lang))
    private val packageIndex: scala.collection.Map[String, scala.collection.Seq[Path]] =
        index = collection.mutable.Map.empty[String, collection.mutable.ListBuffer[Path]]
        rootsForRelease.foreach: root =>
            Files.walk(root).iterator().asScala.filter(Files.isDirectory(_)).foreach: p =>
                if (p.getNameCount > root.getNameCount + 1):
                    packageDotted = p.subpath(1 + root.getNameCount, p.getNameCount).toString.replace(c'/', c'.')
                    index.getOrElseUpdate(packageDotted, new collection.mutable.ListBuffer) += p
        index

    override def hasPackage(pkg: String) = packageIndex.contains(pkg)
    """ Empty string represents root package"""

    override def packages(inPackage: String): Iterable[String] =
        packageIndex.keys.filter(pack => packageContains(inPackage, pack))

    override def classes(inPackage: String): Iterable[BinaryFileEntry] =
        if (inPackage == ClassPath.RootPackage): Nil
        else:
            sigFiles =
                packageIndex.getOrElse(inPackage, Nil).flatMap: p =>
                    Files.list(p).iterator.asScala.filter(_.getFileName.toString.endsWith(".sig"))

            sigFiles.map(f => BinaryFileEntry(f.toPlainFile))

    override def findClassFile(className: String): Option[AbstractFile] =
        if (not className.contains(".")): `None`
        else:
            val (inPackage, classSimpleName) = separatePkgAndClassNames(className)
            packageIndex.getOrElse(inPackage, Nil).iterator.flatMap: p =>
                path = p.resolve(classSimpleName + ".sig")
                if (Files.exists(path)): path.toPlainFile :: Nil else: Nil
            .take(1).toList.headOption

    override def searchLocations: Iterable[AbstractFile] = Iterable.empty  # not necessary to include CT in there
