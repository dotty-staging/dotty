# package dotty.tools.dotc.interactive
import dotty.tools.dotc.classpath.SourceFileEntry
import dotty.tools.dotc.classpath.ClassPath
from dotty.tools.io import *
import dotty.tools.io.PlainFile.toPlainFile
import java.io.File

class LogicalSourcePath(val sourcepath: String, rootPackage: LogicalPackage) extends ClassPath:
    """A ClassPath implementation that can find sources regardless of the directory where they're declared."""
    override def hasPackage(inPackage: String): Boolean = findPackage(inPackage).isDefined

    override def packages(inPackage: String): Iterable[String] =
        match findPackage(inPackage):
        case Some(pkg): packagesIn(pkg, inPackage)
        case `None`: Iterable.empty
    """Return all packages contained inside `inPackage`. Package entries contain the *full name* of the package."""

    override def sources(inPackage: String): Iterable[SourceFileEntry] =
        match findPackage(inPackage):
        case Some(pkg): sourcesIn(pkg)
        case `None`: Iterable.empty
    """Return all sources contained directly inside `inPackage`"""

    private def sourcesIn(pkg: LogicalPackage) = pkg.sources.map(p => SourceFileEntry(p))

    private def packagesIn(pkg: LogicalPackage, prefix: String) =
        val pre = if (prefix.isEmpty): prefix else: s"{prefix}."
        pkg.packages.map(p => pre + p.name)

    override def searchLocations: Iterable[AbstractFile] =
        sourcepath.split(File.pathSeparator).map(s => java.nio.file.Path.of(s).toPlainFile)

    private def findPackage(fullName: String): Option[LogicalPackage] =
        if fullName == "": Option(rootPackage)
        else:
            fullName.split(".").foldLeft(Option(rootPackage))((pkg, name) => pkg.flatMap(_.getPackage(name)))
    """Return the package for the given fullName, if any"""

    override def toString: String = rootPackage.prettyPrint()
