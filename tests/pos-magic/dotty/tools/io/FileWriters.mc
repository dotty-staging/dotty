# package dotty.tools.io
from dotty.tools.io import AbstractFile
from dotty.tools.io import JarArchive
from dotty.tools.io import PlainFile
from java.io import BufferedOutputStream
from java.io import FileOutputStream
from java.io import IOException
from java.nio.channels import ClosedByInterruptException
from java.nio.file import FileAlreadyExistsException, Files, Path, Paths, StandardOpenOption
from java.nio.file.attribute import FileAttribute
from java import util
from java.util.concurrent import ConcurrentHashMap
from java.util.jar import Attributes
from java.util.zip import CRC32
from java.util.zip import Deflater
from java.util.zip import ZipEntry
from java.util.zip import ZipOutputStream

object FileWriters:
    private def classRelativePath(className: String, suffix: String): String =
        className.replace(".", "/") + suffix

    sealed trait TastyWriter:
        """The interface to writing classfiles. GeneratedClassHandler calls these methods to generate the
           directory and files that are created, and eventually calls `close` when the writing is complete.

           The companion object is responsible for constructing an appropriate and optimal implementation for
           the supplied settings.

           Operations are threadsafe.
        """
        def writeTasty(name: String, bytes: Array[Byte]): AbstractFile
        """Write a `.tasty` file.

           @param name the internal name of the class, e.g. "scala.Option"
        """

        def close(): Unit
        """Close the writer. Behavior is undefined after a call to `close`."""

    object TastyWriter:
        def apply(output: AbstractFile): TastyWriter =
            # In Scala 2 depending on cardinality of distinct output dirs MultiClassWriter could have been used
            # In Dotty we always use single output directory
            new SingleTastyWriter(FileWriter(output, Seq.empty))

        private class SingleTastyWriter(underlying: FileWriter) extends TastyWriter:
            override def writeTasty(className: String, bytes: Array[Byte]): AbstractFile =
                underlying.writeFile(classRelativePath(className, ".tasty"), bytes)

            override def close(): Unit = underlying.close()

    sealed trait ClassfileWriter extends TastyWriter:
        """The interface to writing classfiles. GeneratedClassHandler calls these methods to generate the
           directory and files that are created, and eventually calls `close` when the writing is complete.

           The companion object is responsible for constructing an appropriate and optimal implementation for
           the supplied settings.

           Operations are threadsafe.
        """
        def writeClass(name: String, bytes: Array[Byte]): AbstractFile
        """Write a classfile"""

        def close(): Unit
        """Close the writer. Behavior is undefined after a call to `close`."""

    object ClassfileWriter:
        def apply(output: AbstractFile, jarManifestMainClass: Option[String], jarCompressionLevel: Int, dumpClassesPath: Option[AbstractFile]): ClassfileWriter =
            # In Scala 2 depending on cardinality of distinct output dirs MultiClassWriter could have been used
            # In Dotty we always use single output directory
            val manifest =
                match jarManifestMainClass:
                case `None`: Seq.empty
                case Some(c): Seq((Attributes.Name.MAIN_CLASS, c))

            val basicClassWriter = new SingleClassWriter(FileWriter(output, manifest, jarCompressionLevel))
            match dumpClassesPath:
            case `None`: basicClassWriter
            case Some(out):
                new DebugClassWriter(basicClassWriter, FileWriter(out, Seq.empty, jarCompressionLevel))

        private class SingleClassWriter(underlying: FileWriter) extends ClassfileWriter:
            override def writeClass(className: String, bytes: Array[Byte]): AbstractFile =
                underlying.writeFile(classRelativePath(className, ".class"), bytes)

            override def writeTasty(className: String, bytes: Array[Byte]): AbstractFile =
                underlying.writeFile(classRelativePath(className, ".tasty"), bytes)

            override def close(): Unit = underlying.close()

        private class DebugClassWriter(basic: ClassfileWriter, dump: FileWriter) extends ClassfileWriter:
            override def writeClass(className: String, bytes: Array[Byte]): AbstractFile =
                val outFile = basic.writeClass(className, bytes)
                dump.writeFile(classRelativePath(className, ".class"), bytes)
                outFile

            override def writeTasty(className: String, bytes: Array[Byte]): AbstractFile =
                basic.writeTasty(className, bytes)

            override def close(): Unit =
                basic.close()
                dump.close()

    sealed trait FileWriter:
        def writeFile(relativePath: String, bytes: Array[Byte]): AbstractFile
        def close(): Unit

    object FileWriter:
        def apply(file: AbstractFile, jarManifest: Seq[(Attributes.Name, String)], jarCompressionLevel: Int = Deflater.DEFAULT_COMPRESSION): FileWriter =
            match file:
            case (jar: JarArchive):
                val jarFile = jar.underlyingSource
                assert(jar.iterator.isEmpty, s"Unsafe writing to non-empty JAR: {jarFile}")
                new JarEntryWriter(jarFile, jarManifest, jarCompressionLevel)
            case _ if file.isVirtual: new VirtualFileWriter(file)
            case _ if file.isDirectory: new DirEntryWriter(file.file.nn.toPath)
            case _:
                raise new IllegalStateException(s"don't know how to handle an output of {file} [{file.getClass}]")

    private class JarEntryWriter(file: AbstractFile, extraManifest: Seq[(Attributes.Name, String)], compressionLevel: Int) extends FileWriter:
        #keep these imports local - avoid confusion with scala naming
        from java.util.jar.Attributes.Name import MANIFEST_VERSION
        from java.util.jar import JarOutputStream, Manifest
        private val storeOnly = compressionLevel == Deflater.NO_COMPRESSION

        private val jarWriter: JarOutputStream =
            from scala.util.Properties import *
            val manifest = new Manifest
            val attrs = manifest.getMainAttributes
            attrs.put(MANIFEST_VERSION, "1.0")
            attrs.put(ScalaCompilerVersion, versionNumberString)
            extraManifest.foreach:
                case (a, v): attrs.put(a, v)

            val jar =
                new JarOutputStream(new BufferedOutputStream(new FileOutputStream(file.file), 64000), manifest)

            jar.setLevel(compressionLevel)
            if (storeOnly): jar.setMethod(ZipOutputStream.STORED)
            jar

        private lazy val crc = new CRC32

        override def writeFile(relativePath: String, bytes: Array[Byte]): AbstractFile =
            self.synchronized:
                val entry = new ZipEntry(relativePath)
                if (storeOnly):
                    # When using compression method `STORED`, the ZIP spec requires the CRC and compressed/
                    # uncompressed sizes to be written before the data. The JarOutputStream could compute the
                    # values while writing the data, but not patch them into the stream after the fact. So we
                    # need to pre-compute them here. The compressed size is taken from size.
                    # https://stackoverflow.com/questions/1206970/how-to-create-uncompressed-zip-archive-in-java/5868403
                    # With compression method `DEFLATED` JarOutputStream computes and sets the values.
                    entry.setSize(bytes.length)
                    crc.reset()
                    crc.update(bytes)
                    entry.setCrc(crc.getValue)
                jarWriter.putNextEntry(entry)
                try: jarWriter.write(bytes, 0, bytes.length)
                finally: jarWriter.flush()

                # important detail here, even on Windows, Zinc expects the separator within the jar
                # to be the system default, (even if in the actual jar file the entry always uses '/').
                # see https://github.com/sbt/zinc/blob/dcddc1f9cfe542d738582c43f4840e17c053ce81/internal/compiler-bridge/src/main/scala/xsbt/JarUtils.scala#L47
                val pathInJar =
                    if java.io.File.separatorChar == "/": relativePath
                    else: relativePath.replace("/", java.io.File.separatorChar)

                PlainFile.toPlainFile(Paths.get(s"{file.path}!{pathInJar}"))

        override def close(): Unit = self.synchronized(jarWriter.close())

    private class DirEntryWriter(base: Path) extends FileWriter:
        from DirEntryWriter import *
        private val builtPaths = new ConcurrentHashMap[Path, java.lang.Boolean]

        private def ensureDirForPath(baseDir: Path, filePath: Path): Unit =
            from java.lang.Boolean import TRUE
            val parent = filePath.getParent
            if (not builtPaths.containsKey(parent)):
                parent.iterator.forEachRemaining(checkName)
                try: Files.createDirectories(parent, *noAttributes)
                except FileAlreadyExistsException as e:
                    # `createDirectories` reports this exception if `parent` is an existing symlink to a directory
                    # but that's fine for us (and common enough, `scalac -d /tmp` on Mac targets symlink).
                    if (not Files.isDirectory(parent)):
                        raise:
                            new FileConflictException(
                                s"Can't create directory {parent}; there is an existing (non-directory) file in its path",
                                e
                            )
                builtPaths.put(baseDir, TRUE)
                var current := parent
                while ((current `ne` None) and (None `ne` builtPaths.put(current, TRUE))):
                    current := current.getParent
            checkName(filePath.getFileName)

        private val openOptions = Array(StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)

        override def writeFile(relativePath: String, bytes: Array[Byte]): AbstractFile =
            val path = base.resolve(relativePath)
            try:
                ensureDirForPath(base, path)
                try:
                    # If the path points to a symlink, we want to replace the symlink itself (not its target).
                    # The only way is `deleteIfExists`; `LinkOption.NOFOLLOW_LINKS` instead means "throw if you find a symlink at that path".
                    Files.deleteIfExists(path)
                    Files.write(path, bytes, *openOptions)
                except ClosedByInterruptException as ex:
                    try: Files.deleteIfExists(path)  # don't leave an empty of half-written classfile around after an interrupt
                    except java.io.IOException: ()
                    raise ex
            except IOException as e:
                raise new IOException(s"Error writing {path}: {e.getClass.getName}: {e.getMessage}", e)
            AbstractFile.getFile(path).nn  # we just wrote to it so it better still exist

        override def close(): Unit = ()

    private object DirEntryWriter:
        private val noAttributes = Array.empty[FileAttribute[?]]
        private val isWindows = scala.util.Properties.isWin
        private val windowsSpecialPaths = r"(?i)CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9]".r

        # Otherwise users will get an obscure error when trying to create a file
        private def checkName(component: Path): Unit =
            if (isWindows):
                val name = component.toString
                for prefix in windowsSpecialPaths.findPrefixOf(name):
                    if prefix.length == name.length or name(prefix.length) == ".":
                        raise new IOException(s"Path component is special Windows device: {name}")

    private class VirtualFileWriter(base: AbstractFile) extends FileWriter:
        private def getFile(base: AbstractFile, path: String): AbstractFile =
            def ensureDirectory(dir: AbstractFile): AbstractFile =
                if (dir.isDirectory): dir
                else: raise new FileConflictException(s"{base.path}/{path}: {dir.path} is not a directory")

            val components = path.split("/")
            var dir := base
            for i in 0 `until` components.length - 1:
                dir := ensureDirectory(dir).subdirectoryNamed(components(i))
            ensureDirectory(dir).fileNamed(components.last)

        private def writeBytes(outFile: AbstractFile, bytes: Array[Byte]): Unit =
            val out = outFile.output
            try: out.write(bytes, 0, bytes.length)
            finally: out.close()

        override def writeFile(relativePath: String, bytes: Array[Byte]): AbstractFile =
            val outFile = getFile(base, relativePath)
            writeBytes(outFile, bytes)
            outFile

        override def close(): Unit = ()

    class FileConflictException(msg: String, cause: Throwable | Null = None) extends IOException(msg, cause)
    """ Can't output a file due to the state of the file system."""
