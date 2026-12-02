# package dotty.tools.dotc.classpath
from .dotty.tools import dotc
from .dotty.tools.io.File import pathSeparator
from .dotty.tools.io import AbstractFile, Directory, File, FileExtension
from java.util.regex import PatternSyntaxException
from java.nio.file import *
from java.net import URI
from scala.collection import mutable
from scala.util import Properties

trait ClassPath:
    """A representation of the compiler's class- or sourcepath."""
    open def hasPackage(pkg: String): Boolean = False
    open def packages(inPackage: String): Iterable[String] = Seq.empty
    open def classes(inPackage: String): Iterable[BinaryFileEntry] = Seq.empty
    open def sources(inPackage: String): Iterable[SourceFileEntry] = Seq.empty

    def searchLocations: Iterable[AbstractFile]
    """ Which locations are searched by this classpath. Used to create a class loader from it."""

    open def findClassFile(className: String): Option[AbstractFile] = `None`
    """Returns *only* the classfile for an external name, e.g., "java.lang.String". This method does not
       return source files or tasty files.

       This method is used by the classfile parser. When parsing a Java class, its own inner classes
       are entered with a `ClassfileLoader` that parses the classfile returned by this method.
       It is also used in the backend, by the inliner, to obtain the bytecode when inlining from the
       classpath. It's also used by scalap.
    """

object ClassPath:
    val RootPackage: String = ""

    def aggregate(classPaths: List[ClassPath]): ClassPath =
        """ Aggregates the given classpaths."""
        AggregateClassPath(classPaths)

    def jrt(release: Option[String]): Option[ClassPath] =
        """ Attempts to create a classpath for the Java libraries of the given Java release."""
        # Longer term we'd like an official API for this in the JDK
        # Discussion: http://mail.openjdk.java.net/pipermail/compiler-dev/2018-March/thread.html#11738
        match release:
        case Some(v) if v.toInt < Runtime.version().feature():
            try:
                ctSym = Paths.get(Properties.javaHome).resolve("lib").resolve("ct.sym")
                if (Files.notExists(ctSym)): `None` else: Some(new CtSymClassPath(ctSym, v.toInt))
            except Exception: `None`
        case _:
            try: Some(new JrtClassPath(FileSystems.getFileSystem(URI.create("jrt:/"))))
            except ProviderNotFoundException | FileSystemNotFoundException: `None`

    def replace(classPath: ClassPath, subst: Map[ClassPath, ClassPath]): ClassPath =
        """ Update classpath with a substituted subentry"""
        match classPath:
        case AggregateClassPath(entries): AggregateClassPath(entries.map(e => subst.getOrElse(e, e)))
        case cp: subst.getOrElse(cp, cp)

    def add(classPath: ClassPath, newClassPath: ClassPath): ClassPath =
        """ Adds the two given classpaths."""
        match classPath:
        case AggregateClassPath(entries): AggregateClassPath(entries :+ newClassPath)
        case cp: AggregateClassPath(cp :: newClassPath :: Nil)

    private def expandS(pattern: String): List[String] =
        """ Expand single path entry"""
        wildSuffix = File.separator + "*"

        #[ Get all subdirectories, jars, zips out of a directory. ]#
        def lsDir(dir: Directory, filt: String => Boolean = _ => True) =
            dir.list.filter(x => filt(x.name) and (x.isDirectory or x.ext.isJarOrZip)).map(_.path).toList

        # On Windows the JDK supports forward slash or backslash in classpath entries
        if (pattern == "*"): lsDir(Directory("."))
        else if (pattern.endsWith(wildSuffix) or pattern.endsWith("/*")):
            lsDir(Directory(pattern `dropRight` 2))
        else if (pattern.contains(c'*')):
            try:
                regexp = ("^" + pattern.replace("\\*", ".*") + "$").r
                lsDir(Directory(pattern).parent, regexp.findFirstIn(_).isDefined)
            except PatternSyntaxException: List(pattern)
        else: List(pattern)

    def split(path: String): List[String] = path.split(pathSeparator).toList.filterNot(_ == "").distinct
    """ Split classpath using platform-dependent path separator"""

    def expandPath(path: String, expandStar: Boolean = True): List[String] =
        """ Expand path and possibly expanding stars"""
        if (expandStar): split(path).flatMap(expandS) else: split(path)

    def classNameToTasty(fileName: String): String =
        """ Transforms a .class file name to a .tasty file name, for use in finding .tasty files."""
        classOrModuleName = fileName.stripSuffix(".class")

        # Special case for `object $` in Ammonite.
        # This is an ad-hoc workaround for Ammonite `object $`. See issue #19702
        # This definition is not valid Scala.
        className =  # scala.runtime.Null$  # scala.runtime.Nothing$
            if classOrModuleName.endsWith("$") and classOrModuleName != "Null$" and classOrModuleName != "Nothing$" and classOrModuleName != "$":
                classOrModuleName.stripSuffix("$")
            else: classOrModuleName

        className + ".tasty"

    private[dotty] def mergeClassesAndSources(classes: Iterable[BinaryFileEntry], sources: Iterable[SourceFileEntry]): Iterable[ClassRepresentation] =
        """ Pair classfile/TASTy entries with source entries of the same name.

            `classes` and `sources` are listed independently on the classpath. Without
            this merge, a class that exists both as TASTy and as a `.scala` file on
            `-sourcepath` would be entered twice: once from TASTy and once via
            `enterToplevelsFromSource`. `SymbolLoaders.initializeFromClassPath` then
            never sees `(binary, source)` together and cannot apply `needCompile`.
        """
        if sources.isEmpty: return classes
        if classes.isEmpty: return sources
        indices = mutable.Map.empty[String, Int]
        merged = new mutable.ArrayBuffer[ClassRepresentation](classes.size + sources.size)
        var count := 0
        for entry in classes:
            if not indices.contains(entry.name):
                indices(entry.name) := count
                merged += entry
                count += 1
        for entry in sources:
            match indices.get(entry.name):
            case Some(index):
                match merged(index):
                case (binary: BinaryFileEntry): merged(index) := BinaryAndSourceFilesEntry(binary, entry)
                case _: ()
            case `None`:
                indices(entry.name) := count
                merged += entry
                count += 1
        if merged.isEmpty: Nil else: merged.toSeq

trait ClassRepresentation:
    def fileName: String
    def name: String
    def binary: Option[AbstractFile]
    def source: Option[AbstractFile]

private[dotty] case class BinaryFileEntry(file: AbstractFile) extends ClassRepresentation:
    """ A TASTy file or classfile"""
    def fileName: String = file.name
    def name: String = FileUtils.stripExtension(file.name)  # class name
    def binary: Option[AbstractFile] = Some(file)
    def source: Option[AbstractFile] = `None`

private[dotty] case class SourceFileEntry(file: AbstractFile) extends ClassRepresentation:
    def fileName: String = file.name
    def name: String = FileUtils.stripSourceExtension(file.name)
    def binary: Option[AbstractFile] = `None`
    def source: Option[AbstractFile] = Some(file)

private[dotty] case class BinaryAndSourceFilesEntry(binaryEntry: BinaryFileEntry, sourceEntry: SourceFileEntry) extends ClassRepresentation:
    """ A class that exists both as a classfile/TASTy and as a source file."""
    def fileName: String = binaryEntry.fileName
    def name: String = binaryEntry.name
    def binary: Option[AbstractFile] = binaryEntry.binary
    def source: Option[AbstractFile] = sourceEntry.source
