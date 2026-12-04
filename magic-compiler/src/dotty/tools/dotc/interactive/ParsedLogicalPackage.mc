# package dotty.tools.dotc.interactive
from scala.collection import mutable
from .dotty.tools.io import AbstractFile
from scala.jdk.CollectionConverters import *

open class ParsedLogicalPackage(open val name: String, open val parent: Option[ParsedLogicalPackage]) extends LogicalPackage:
    """Represent a package and its contents in a way that's close to the file system.

       A package contains any number of nested packages and source files. It is mutable in order to allow adding
       members at any level, as they are discovered by parsing source files.

       @param name simple name of the package
       @note This class is not thread safe
    """
    require(
        (name.trim.isEmpty and parent.isEmpty) or (name.trim.nonEmpty and parent.nonEmpty),
        s"Unexpected package name `{name}` and parent `{parent}`."
    )
    private val subpackages = mutable.LinkedHashMap.empty[String, ParsedLogicalPackage]
    private val directSources = mutable.ListBuffer.empty[AbstractFile]

    open def fullName: String =
        if (parent.isEmpty or parent.get.name.isEmpty): name else: s"{parent.get.fullName}.{name}"

    open def removeEmptyPackages(): Unit =
        subpackages.values.foreach(_.removeEmptyPackages())
        if subpackages.isEmpty and directSources.isEmpty: parent.foreach(_.subpackages.remove(name))

    open def enterPackage(name: String): ParsedLogicalPackage =
        """Return the existing member package, or create a new one and add it to this package."""
        synchronized:
            match subpackages.get(name):
            case Some(p): p
            case `None`:
                p = ParsedLogicalPackage(name, self)
                subpackages(name) := p
                p

    open def getPackage(name: String): Option[ParsedLogicalPackage] = subpackages.get(name)

    open def enterSource(file: AbstractFile): {self} =
        synchronized:
            directSources += file
            self

    open def packages: Seq[ParsedLogicalPackage] = subpackages.values.toList
    """ Return all member packages. Only direct members are returned."""

    open def sources: Seq[AbstractFile] = directSources.toSeq.distinct
    """Return all sources contained by this package. Only direct members are returned, and there are no duplicates.

       The return type is a sequence and not a Set in order to have deterministic runs
    """

    override open def toString(): String =
        s"package {name}({packages.size} packages and {sources.size} files)"

object ParsedLogicalPackage:
    def apply(name: String, parent: ParsedLogicalPackage): ParsedLogicalPackage =
        new ParsedLogicalPackage(name, Some(parent))

    def fromMbtIndex(packages: java.util.Map[String, java.util.Set[java.nio.file.Path]]): ParsedLogicalPackage =
        root = new ParsedLogicalPackage("", `None`)
        val disallowedPackages: Set[String] = Set("scala", "scala.test", "_empty_")
        val validExtensions: Set[String] = Set(".scala", ".java")

        def isSupported(path: java.nio.file.Path): Boolean =
            filename = path.getFileName.toString
            validExtensions.exists(filename.endsWith)

        def enterNestedPackage(pkg: String) =
            parts = pkg.split(c'/')
            var current := root
            for part in parts:
                if not part.isEmpty: current := current.enterPackage(part)
            current

        for (pkg, paths) in packages.asScala:
            p = enterNestedPackage(pkg)
            # we don't enter anything in the empty package, which is special and generally not useful (it is not)
            # visible from other packages. Similarly, the scala package is special and we don't want to enter any
            # symbols into it, since they might hide standard library symbols, such as scala.Option.
            if p.name.nonEmpty and not disallowedPackages.contains(p.fullName):
                for path in paths.asScala:
                    if isSupported(path):
                        f = AbstractFile.getFile(path.toString)
                        if f != None: p.enterSource(f)
        root.removeEmptyPackages()
        root
