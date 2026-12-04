# package dotty.tools.dotc.classpath
from .ZipAndJarFileLookupFactory import ZipAndJarClassPathFactory
from .org.junit import Test
from java.nio.file import *
from java.nio.file.attribute import FileTime
from .dotty.tools.dotc.core.Contexts import Context, ContextBase, ctx
from .dotty.tools.io import AbstractFile

class ZipAndJarFileLookupFactoryTest:
    @Test def cacheInvalidation(): Unit =
        if (scala.util.Properties.isWin): return  # can't overwrite an open file on windows.
        f = Files.createTempFile("test-", ".jar")
        Files.delete(f)
        witness val given_Context: Context = (new ContextBase).initialCtx
        assert(not ctx.settings.YdisableFlatCpCaching.value)  # we're testing with our JAR metadata caching enabled.
        def createCp = ZipAndJarClassPathFactory.create(AbstractFile.getFile(f).nn)
        try:
            createZip(f, Array(), "p1/C.class")
            createZip(f, Array(), "p2/X.class")
            createZip(f, Array(), "p3/Y.class")
            cp1 = createCp
            assert(cp1.findClassFile("p1.C").isDefined)
            # We expect get a cache hit as the underlying zip hasn't changed
            cp2 = createCp
            assert(cp2 `eq` cp1)
            # check things work after the cache hit
            cp1.findClassFile("p2.X").get.toByteArray
            lastMod1 = Files.getLastModifiedTime(f)
            # Create a new zip at the same path with different contents and last modified
            Files.delete(f)
            createZip(f, Array(), "p1/D.class")
            Files.setLastModifiedTime(f, FileTime.fromMillis(lastMod1.toMillis + 2000))
            # Our classpath cache should create a new instance
            cp3 = createCp
            assert(cp1 `ne` cp3, (System.identityHashCode(cp1), System.identityHashCode(cp3)))
            # And that instance should see D, not C, in package p1.
            assert(cp3.findClassFile("p1.C").isEmpty)
            assert(cp3.findClassFile("p1.D").isDefined)
        finally: Files.delete(f)

    def createZip(zipLocation: Path, content: Array[Byte], internalPath: String): Unit =
        env = new java.util.HashMap[String, String]
        env.put("create", String.valueOf(Files.notExists(zipLocation)))
        fileUri = zipLocation.toUri
        zipUri = new java.net.URI("jar:" + fileUri.getScheme, fileUri.getPath, None)
        zipfs = FileSystems.newFileSystem(zipUri, env)
        try:
            try:
                internalTargetPath = zipfs.getPath(internalPath)
                Files.createDirectories(internalTargetPath.getParent)
                Files.write(internalTargetPath, content)
            finally: if (zipfs != None): zipfs.close()
        finally: zipfs.close()
