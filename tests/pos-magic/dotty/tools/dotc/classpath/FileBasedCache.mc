# package dotty.tools.dotc
# package classpath
from java.io import File
from java.nio.file import Files
from java.nio.file.attribute import BasicFileAttributes, FileTime
from .dotty.tools.io import AbstractFile, FileZipArchive
from .dotty.tools.dotc.core.Contexts import *
from .FileUtils import *

private[classpath] class FileBasedCache[T]:
    private case class Stamp(lastModified: FileTime, fileKey: Object)
    private val cache = collection.mutable.Map.empty[java.nio.file.Path, (Stamp, T)]

    def getOrCreate(path: java.nio.file.Path, create: () => T): T =
        cache.synchronized:
            attrs = Files.readAttributes(path, classOf[BasicFileAttributes])
            lastModified = attrs.lastModifiedTime()
            # only null on some platforms, but that's okay, we just use the last modified timestamp as our stamp
            fileKey = attrs.fileKey()
            stamp = Stamp(lastModified, fileKey)
            match cache.get(path):
            case Some((cachedStamp, cached)) if cachedStamp == stamp: cached
            case _:
                value = create()
                cache.put(path, (stamp, value))
                value

    # TODO support closing
    # cache.valuesIterator.foreach(_.close())
    def clear(): Unit = cache.synchronized(cache.clear())
