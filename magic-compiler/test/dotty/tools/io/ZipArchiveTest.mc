# package dotty.tools.io
from .ZipArchive import FileZipArchive
from java.io import IOException
from java.net import URI, URL, URLClassLoader
from java.nio.file import Files, Path, Paths
from .org.junit.Assert import *
from .org.junit import Test
from scala.util.chaining import *
from scala.util import Using

class ZipArchiveTest:
    @Test def corruptZip(): Unit =
        f = Files.createTempFile("test", ".jar")
        fza = new FileZipArchive(f, "17")
        try:
            fza.iterator
            assert(False)
        except IOException as ex: ()
        finally: Files.delete(f)

    @Test def missingFile(): Unit =
        f = Paths.get("xxx.does.not.exist")
        fza = new FileZipArchive(f, "17")
        try:
            fza.iterator
            assert(False)
        except IOException as ex: ()

    private val bootClassLoader: ClassLoader = ClassLoader.getPlatformClassLoader

    private def classLoader(location: URI): ClassLoader =
        new URLClassLoader(Array(location.toURL), bootClassLoader)

    private def manifestAt(location: URI): URL =
        classLoader(location).getResource("META-INF/MANIFEST.MF")

    private def createTestZip(): Path =
        Files.createTempFile("junit", ".zip").tap: f =>
            from java.util.zip import *
            Using.resource(new ZipOutputStream(Files.newOutputStream(f))): zout =>
                zout.setLevel(Deflater.NO_COMPRESSION)
                zout.setMethod(ZipOutputStream.STORED)
                entry = new ZipEntry("foo.class")
                bytes = "hello, world".getBytes
                entry.setSize(bytes.length)
                entry.setCompressedSize(bytes.length)
                entry.setCrc((new CRC32).tap(_.update(bytes, 0, bytes.length)).getValue)
                zout.putNextEntry(entry)
                zout.write(bytes, 0, bytes.length)
                zout.closeEntry()
                ()
    # zipfs doesn't write size field in file header as required by URLZipArchive
    #private def createTestZip2(): Path = {
    #import java.nio.file.FileSystems
    #import java.net.URI
    #import scala.util.chaining.*
    #import scala.jdk.CollectionConverters.*
    #val f = Files.createTempFile("junit", ".zip")
    #Files.delete(f)
    #val uri = URI.create(s"jar:${f.toUri}")
    #val env = Map("create" -> "true").asJava
    #Using.resource(FileSystems.newFileSystem(uri, env)) { fs =>
    #  val path = fs.getPath("foo.class")
    #  val bytes = "hello, world".getBytes
    #  Files.write(path, bytes)
    #}
    #f.tap(println(_))
    #}
