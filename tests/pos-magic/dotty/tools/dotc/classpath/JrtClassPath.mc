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

private[classpath] class JrtClassPath(fs: java.nio.file.FileSystem) extends ClassPath:
    """Implementation `ClassPath` based on the JDK 9 encapsulated runtime modules (JEP-220)

       https://bugs.openjdk.java.net/browse/JDK-8066492 is the most up to date reference
       for the structure of the jrt:// filesystem.

       The implementation assumes that no classes exist in the empty package.
    """
    from java.nio.file import Path
    private val dir: Path = fs.getPath("/packages")
    # Right now the compiler always asks for those at the root package anyway (inPackage == ""),
    # and we have no way to query the file system for "entries without a dot in their name",
    # so might as well cache them
    private val allPackages = listFiles(dir).map(f => f.getFileName.toString)
    private val emptyPathArray = Array.empty[Path]

    private def listFiles(dir: Path): Array[Path] =
        stream = Files.list(dir)
        try: stream.toArray(n => new Array[Path](n))
        finally: stream.close()

    # e.g. "java.lang" -> Seq("/modules/java.base")
    # On a modern JDK there are 100s of packages,
    # most of which are never going to be needed because they're internal implementation details,
    # so we lazy-load modules from the ones we need
    private val cachedPackageToModuleBases = mutable.Map.empty[String, Array[Path]]

    private def packageToModuleBases(pkg: String): Array[Path] =
        match cachedPackageToModuleBases.get(pkg):
        case Some(ps): ps
        case `None`:
            # Files.exists inside JRT uses exceptions internally which is slow (according to a profiling trace),
            # since we have `allPackages` cached anyway, use it.
            # No TOCTOU bug here, we're inside JRT so nothing will get modified (unless something has gone horribly wrong).
            moduleFiles =  # toRealPath to follow symlinks
                if allPackages.contains(pkg): listFiles(dir.resolve(pkg)).map(_.toRealPath()) else: emptyPathArray

            cachedPackageToModuleBases(pkg) := moduleFiles
            moduleFiles

    override def hasPackage(pkg: String): Boolean = packageToModuleBases(pkg).nonEmpty

    override def packages(inPackage: String): Iterable[String] =
        if inPackage == "": allPackages.filter(p => not p.contains(c'.'))
        else:
            start = inPackage + "."
            allPackages.filter(p => p.startsWith(start) and p.lastIndexOf(c'.') == inPackage.length)

    private val cachedClasses = mutable.Map.empty[String, Map[String, BinaryFileEntry]]

    private def classesByName(inPackage: String): Map[String, BinaryFileEntry] =
        match cachedClasses.get(inPackage):
        case Some(cs): cs
        case `None`:
            cs =
                packageToModuleBases(inPackage).iterator.flatMap(pkg => listFiles(pkg.resolve(inPackage.replace(c'.', JFile.separatorChar)))).map(f => f.toPlainFile).filter(f => f.ext.isClass).map(f => (f.name, BinaryFileEntry(f))).toMap

            cachedClasses(inPackage) := cs
            cs

    override def classes(inPackage: String): Iterable[BinaryFileEntry] = classesByName(inPackage).values

    override def findClassFile(className: String): Option[AbstractFile] =
        val (pkg, cls) = separatePkgAndClassNames(className)
        # Because the compiler asks about `classes` first and then requests classfiles,
        # this will in practice be cached
        classesByName(pkg).get(cls + ".class").map(_.file)

    override def searchLocations: Iterable[AbstractFile] = Iterable.empty  # not necessary to include JRT in there
