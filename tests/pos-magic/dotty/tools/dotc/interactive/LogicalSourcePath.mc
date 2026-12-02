# package dotty.tools.dotc.interactive
from .dotty.tools.dotc.classpath import SourceFileEntry
from .dotty.tools.dotc.classpath import ClassPath
from .dotty.tools.io import *
from .dotty.tools.io.PlainFile import toPlainFile
from java.io import File

open class LogicalSourcePath(open val sourcepath: String, rootPackage: LogicalPackage) extends ClassPath:
    """A ClassPath implementation that can find sources regardless of the directory where they're declared."""
    override open def hasPackage(inPackage: String): Boolean = findPackage(inPackage).isDefined

    override open def packages(inPackage: String): Iterable[String] =
        """ Return all packages contained inside `inPackage`. Package entries contain the *full name* of the package."""
        match findPackage(inPackage):
        case Some(pkg): packagesIn(pkg, inPackage)
        case `None`: Iterable.empty

    override open def sources(inPackage: String): Iterable[SourceFileEntry] =
        """ Return all sources contained directly inside `inPackage`"""
        match findPackage(inPackage):
        case Some(pkg): sourcesIn(pkg)
        case `None`: Iterable.empty

    private def sourcesIn(pkg: LogicalPackage) = pkg.sources.map(p => SourceFileEntry(p))

    private def packagesIn(pkg: LogicalPackage, prefix: String) =
        pre = if (prefix.isEmpty): prefix else: s"{prefix}."
        pkg.packages.map(p => pre + p.name)

    override open def searchLocations: Iterable[AbstractFile] =
        sourcepath.split(File.pathSeparator).map(s => java.nio.file.Path.of(s).toPlainFile)

    private def findPackage(fullName: String): Option[LogicalPackage] =
        """ Return the package for the given fullName, if any"""
        if fullName == "": Option(rootPackage)
        else:
            fullName.split(c'.').foldLeft(Option(rootPackage))((pkg, name) => pkg.flatMap(_.getPackage(name)))

    override open def toString: String = rootPackage.prettyPrint()
