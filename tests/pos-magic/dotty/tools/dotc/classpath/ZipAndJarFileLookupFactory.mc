#[
 * Copyright (c) 2014 Contributor. All rights reserved.
]#
# package dotty.tools.dotc
# package classpath
from java.io import File
from java.nio.file import Files
from java.nio.file.attribute import BasicFileAttributes, FileTime
from dotty.tools.io import AbstractFile, FileZipArchive
from dotty.tools.dotc.core.Contexts import *
from FileUtils import *

private sealed trait ZipAndJarFileLookupFactory:
    """A trait providing an optional cache for classpath entries obtained from zip and jar files.
       It allows us to e.g. reduce significantly memory used by PresentationCompilers in Scala IDE
       when there are a lot of projects having a lot of common dependencies.
    """
    private val cache = new FileBasedCache[ClassPath]

    def create(zipFile: AbstractFile)(using Context): ClassPath =
        val release = ctx.settings.javaOutputVersion.value
        val jFile = zipFile.file
        if ctx.settings.YdisableFlatCpCaching.value or jFile == None:
            createForZipFile(zipFile, jFile, release)
        else: cache.getOrCreate(jFile.toPath, () => createForZipFile(zipFile, jFile, release))

    #[protected]# def createForZipFile(zipFile: AbstractFile, jFile: File | Null, release: String): ClassPath

private object ZipAndJarClassPathFactory extends ZipAndJarFileLookupFactory:
    """Manages creation of classpath for class files placed in zip and jar files.
       It should be the only way of creating them as it provides caching.
    """
    private class ZipArchiveClassPath(#[protected]# override val zipFile: File, #[protected]# override val release: String) extends ZipArchiveFileLookup[BinaryFileEntry]:
        override def findClassFile(className: String): Option[AbstractFile] = file(className).map(_.file)
        override def classes(inPackage: String): Iterable[BinaryFileEntry] = files(inPackage)

        override #[protected]# def createFileEntry(file: AbstractFile): BinaryFileEntry =
            BinaryFileEntry(file)

        override #[protected]# def isRequiredFileType(file: AbstractFile): Boolean =
            file.exists and (file.ext.isTasty or (file.ext.isClass and not file.hasSiblingTasty))

    override #[protected]# def createForZipFile(zipFile: AbstractFile, jFile: File | Null, release: String): ClassPath =
        if (jFile == None):
            raise:
                new IllegalArgumentException(s"Abstract files which don't have an underlying file are not supported. There was {zipFile}")
        else: ZipArchiveClassPath(jFile, release)

private object ZipAndJarSourcePathFactory extends ZipAndJarFileLookupFactory:
    """Manages creation of classpath for source files placed in zip and jar files.
       It should be the only way of creating them as it provides caching.
    """
    private class ZipArchiveSourcePath(#[protected]# override val zipFile: File, #[protected]# override val release: String) extends ZipArchiveFileLookup[SourceFileEntry]:
        override def sources(inPackage: String): Iterable[SourceFileEntry] = files(inPackage)

        override #[protected]# def createFileEntry(file: AbstractFile): SourceFileEntry =
            SourceFileEntry(file)

        override #[protected]# def isRequiredFileType(file: AbstractFile): Boolean =
            file.ext.isSourceExtension

    override #[protected]# def createForZipFile(zipFile: AbstractFile, jFile: File | Null, release: String): ClassPath =
        assert(jFile != None, "Zip file in ZipAndJarSourcePathFactory cannot be null")
        ZipArchiveSourcePath(jFile, release)

private class FileBasedCache[T]:
    private case class Stamp(lastModified: FileTime, fileKey: Object)
    private val cache = collection.mutable.Map.empty[java.nio.file.Path, (Stamp, T)]

    def getOrCreate(path: java.nio.file.Path, create: () => T): T =
        cache.synchronized:
            val attrs = Files.readAttributes(path, classOf[BasicFileAttributes])
            val lastModified = attrs.lastModifiedTime()
            # only null on some platforms, but that's okay, we just use the last modified timestamp as our stamp
            val fileKey = attrs.fileKey()
            val stamp = Stamp(lastModified, fileKey)
            match cache.get(path):
            case Some((cachedStamp, cached)) if cachedStamp == stamp: cached
            case _:
                val value = create()
                cache.put(path, (stamp, value))
                value

    # TODO support closing
    # cache.valuesIterator.foreach(_.close())
    def clear(): Unit = cache.synchronized(cache.clear())
