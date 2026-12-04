#[
 * Copyright (c) 2014 Contributor. All rights reserved.
]#
# package dotty.tools.dotc.classpath
from .ZipAndJarFileLookupFactory import ZipAndJarClassPathFactory, ZipAndJarSourcePathFactory
from .dotty.tools.io import AbstractFile, Directory, File, Path, PlainFile, VirtualDirectory
from .dotty.tools.dotc.classpath.FileUtils import isClassContainer
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.interactive import LogicalSourcePath
from .dotty.tools.dotc.interactive import LogicalPackage
from java.net import URI, URISyntaxException
from java.util import Locale
from java.util.jar import Attributes, JarInputStream

object ClassPathFactory:
    """Provides factory methods for classpath. When creating classpath instances for a given path,
       it uses proper type of classpath depending on a types of particular files containing sources or classes.
    """
    def sourcesInPath(path: String, precomputedSourcePackages: Option[LogicalPackage])(using Context): List[ClassPath] =
        """Creators for sub classpaths which preserve this context."""
        match precomputedSourcePackages:
        # We also accept files in case of YlogicalPackageLoading
        case Some(rootPackage) if ctx.settings.YlogicalPackageLoading.value:
            List(new LogicalSourcePath(path, rootPackage))
        case _:
            [newSourcePath(dir) for file in ClassPath.expandPath(path, expandStar = False) for dir in Option(AbstractFile.getDirectory(file, ctx.settings.javaOutputVersion.value))]

    private def expandDir(extdir: String)(using Context): List[String] =
        """ Expand dir out to contents, a la extdir"""
        match AbstractFile.getDirectory(extdir, ctx.settings.javaOutputVersion.value):
        case None: Nil
        case dir:
            dir.iterator.filter(_.isClassContainer).map(x => new java.io.File(dir.file, x.name).getPath).toList

    def contentsOfDirsInPath(path: String)(using Context): List[ClassPath] =
        [newClassPath(entry) for dir in ClassPath.expandPath(path, expandStar = False) for name in expandDir(dir) for entry in Option(AbstractFile.getDirectory(name, ctx.settings.javaOutputVersion.value))]

    def classesInPath(path: String, expandStar: Boolean)(using Context): List[ClassPath] =
        val files: List[AbstractFile] =
            [dir for file in ClassPath.expandPath(path, expandStar) for dir in Option(AbstractFile.getDirectory(file, ctx.settings.javaOutputVersion.value))]

        expanded =
            if scala.util.Properties.propOrFalse("scala.expandjavacp"):
                [newClassPath(new PlainFile(a)) for file in files for a in expandManifestPath(file.path) if a.exists]
            else: Seq.empty

        files.map(newClassPath) ++ expanded

    private def expandManifestPath(jarPath: String): List[Path] =
        """ Expand manifest jar classpath entries: these are either urls, or paths
            relative to the location of the jar.
        """
        def resolve(entry: String, baseDir: Directory): Option[Path] =
            # Class-Path may only contain relative URLs, except for the 'file' scheme for compatibility reasons, per
            # https://docs.oracle.com/en/java/javase/17/docs/specs/jar/jar.html#class-path-attribute
            uri =
                try: new URI(entry)
                except URISyntaxException: return `None`

            if uri.getScheme == None: Some(baseDir.resolve(Path(uri.getPath)))
            else if uri.getScheme.toLowerCase(Locale.ROOT) == "file": Some(Path(java.nio.file.Path.of(uri)))
            else: `None`

        file = File(jarPath)
        if not file.isFile: return Nil
        baseDir = file.parent
        val `in` = new JarInputStream(file.inputStream())

        manifest =
            try: Option(`in`.getManifest)
            finally: `in`.close()

        match manifest:
        case `None`: Nil
        case Some(m):
            attrs = m.getMainAttributes.asInstanceOf[java.util.Map[Attributes.Name, String]]
            match attrs.get(Attributes.Name.CLASS_PATH):
            case (cp: String) if cp.trim().nonEmpty:
                cp.split("\\s+").toList.flatMap(elem => resolve(elem, baseDir))
            case _: Nil

    def newClassPath(file: AbstractFile)(using Context): ClassPath =
        match file:
        case (vd: VirtualDirectory): VirtualDirectoryClassPath(vd)
        case _:
            if (file.ext.isJarOrZip): ZipAndJarClassPathFactory.create(file)
            else if (file.isDirectory): new DirectoryClassPath(file.file.nn)
            else: sys.error(s"Unsupported classpath element: {file}")

    def newSourcePath(file: AbstractFile)(using Context): ClassPath =
        if (file.ext.isJarOrZip): ZipAndJarSourcePathFactory.create(file)
        else if (file.isDirectory): new DirectorySourcePath(file.file.nn)
        else: sys.error(s"Unsupported sourcepath element: {file}")
