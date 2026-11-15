# package dotty.tools.dotc.interactive
from dotty.tools.dotc.ast import untpd
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.StdNames import nme
from dotty.tools.dotc.parsing import JavaParsers
from dotty.tools.dotc.parsing import Parsers
from dotty.tools.dotc.util import SourceFile
from dotty.tools.io import AbstractFile
from dotty.tools.io import FileExtension
from dotty.tools.io import Path
from dotty.tools.dotc.classpath import ClassPath
from scala.io import Codec

class LogicalPackagesProvider(sourcePath: String):
    """A compiler component that adds support for parsing Scala and Java source files and finding out
       the logical package structure of the whole source path.
    """
    def root(using Context): LogicalPackage =
        """Parse all source files in the sourcepath and build the logical package structure."""
        val pkg: ParsedLogicalPackage = newPackage()

        val sourceRoots =
            allSources(sourcePath).map: f =>
                SourceFile(f, ctx.settings.sourceroot.value, Codec(ctx.settings.encoding.value))

        for sourceFile in sourceRoots:
            try: parseSourceFile(sourceFile, pkg)
            except Exception as e: ()
        # Silently ignore parsing errors
        pkg

    private def newPackage(): ParsedLogicalPackage = new ParsedLogicalPackage("", `None`)

    private def parseSourceFile(sourceFile: SourceFile, rootPackage: ParsedLogicalPackage)(using Context): Unit =
        val fileName = sourceFile.path
        if sourceFile.ext == FileExtension.Scala: parseScalaSourceFile(sourceFile, rootPackage)
        else if sourceFile.ext == FileExtension.Java: parseJavaSourceFile(sourceFile, rootPackage)

    private def parseScalaSourceFile(sourceFile: SourceFile, rootPackage: ParsedLogicalPackage)(using Context): Unit =
        try:
            # Use OutlineParser for fast parsing that skips method bodies
            val parser = new Parsers.OutlineParser(sourceFile)
            val tree = parser.parse()
            val traverser = new SourceFileTraverser(sourceFile, rootPackage)
            traverser.traverse(tree)
        except Exception as e: ()

    # Silently ignore parsing errors

    private def parseJavaSourceFile(sourceFile: SourceFile, rootPackage: ParsedLogicalPackage)(using Context): Unit =
        try:
            # Use OutlineJavaParser for fast parsing
            val parser = new JavaParsers.OutlineJavaParser(sourceFile)
            val tree = parser.parse()
            # Traverse the tree to extract package info
            val traverser = new SourceFileTraverser(sourceFile, rootPackage)
            traverser.traverse(tree)
        except Exception as e: ()

    # Silently ignore parsing errors

    private class SourceFileTraverser(sourceFile: SourceFile, rootPackage: ParsedLogicalPackage):
        """Traverse an untyped AST to extract package and class definitions."""
        private var currentPackage := rootPackage

        def traverse(tree: untpd.Tree): Unit =
            match tree:
            case untpd.Thicket(trees): trees.foreach(traverse)
            case (pkg: untpd.PackageDef): traversePackageDef(pkg)
            case (_: untpd.MemberDef):
                # Top-level class or object in default package
                currentPackage.enterSource(sourceFile.file.nn)
            case _: ()

        private def traversePackageDef(pkg: untpd.PackageDef): Unit =
            # Navigate to the package
            val pkgName = packageNameFromTree(pkg.pid)

            val newCurrentPackage =
                var current := currentPackage
                for part in pkgName.split("."):
                    if part.nonEmpty: current := current.enterPackage(part)
                current

            # Traverse nested definitions
            val oldPackage = currentPackage
            currentPackage := newCurrentPackage
            pkg.stats.foreach(traverse)
            currentPackage := oldPackage

        private def packageNameFromTree(tree: untpd.Tree): String =
            match tree:
            case untpd.Ident(name):
                if (name == nme.ROOT or name == nme.EMPTY_PACKAGE or name == nme.EMPTY): "" else: name.toString
            case untpd.Select(qual, name):
                val qualName = packageNameFromTree(qual)
                if (qualName.isEmpty): name.toString else: s"{qualName}.{name.toString}"
            case _: ""

    private def allSources(srcPath: String)(using Context): Seq[AbstractFile] =
        """Return all Scala and Java sources from the given sourcepath string."""
        val entries = ClassPath.split(srcPath)

        def isRelevantFile(path: String) =
            path.endsWith(FileExtension.Scala.withDot) or path.endsWith(FileExtension.Java.withDot)

        # avoid using IO operation, assume standard extensions, Metals sends files so no sense checking for directories eagerly
        val rootDirs = entries.filter(f => not isRelevantFile(f))
        val rootFiles = [f for e in entries if isRelevantFile(e) for f in Option(AbstractFile.getFile(e))]
        rootFiles ++ rootDirs.flatMap(dir =>
            Option(AbstractFile.getDirectory(dir, ctx.settings.javaOutputVersion.value)).toSeq.flatMap:
                sourcesIn(_, FileExtension.Scala.toLowerCase, FileExtension.Java.toLowerCase)
        )

    private def sourcesIn(dir: AbstractFile, extensions: *String)(using Context): Seq[AbstractFile] =
        """Recursively find all source files with given extensions in a directory."""
        dir.iterator.toSeq.flatMap: file =>
            if (file.isDirectory): sourcesIn(file, *extensions)
            else if (extensions.exists(ext => file.name.endsWith(s".{ext}"))): Seq(file)
            else: Seq.empty[AbstractFile]
