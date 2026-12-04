# package dotty.tools.dotc.interactive
from .dotty.tools.io import AbstractFile

trait LogicalPackage:
    """A logical package representation. This is disconnected from the file system, and faithfully
       represents the nesting of packages and sources that contribute classes to those packages.
    """
    def name: String
    def packages: Seq[LogicalPackage]

    def sources: Seq[AbstractFile]
    """Return all sources contained by this package. Only direct members are returned, and there are no duplicates."""

    def getPackage(name: String): Option[LogicalPackage]
    open def prettyPrint(): String = prettyPrintWith().toString().stripTrailing().stripIndent()

    private def prettyPrintWith(indent: Int = 0, sb: StringBuilder = new StringBuilder): StringBuilder =
        sb ++= " " * indent
        sb ++= s"{name}\n"
        packages.sortBy(_.name).foreach(_.prettyPrintWith(indent + 4, sb))
        sources.foreach: s =>
            sb ++= " " * (indent + 4)
            sb ++= s.name + "\n"
        sb
