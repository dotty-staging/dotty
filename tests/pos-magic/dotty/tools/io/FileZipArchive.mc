# package dotty.tools.io
from java.io import FilterInputStream, IOException, InputStream, OutputStream
from java.nio.file import Files
from java.util.zip import ZipEntry, ZipFile
from java.util.jar import JarFile
from scala.collection import mutable
from .ZipArchive import *

private[io] class FileZipArchive(jpath: JPath, release: String) extends ZipArchive(jpath):
    """ ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''"""
    private def openZipFile(): ZipFile =
        try:
            if file.nn.getName.endsWith(".jar"):
                new JarFile(
                    file,
                    True,
                    ZipFile.OPEN_READ,
                    if release == "": Runtime.version() else: Runtime.Version.parse(release)
                )
            else: new ZipFile(file)
        except IOException as ioe: raise new IOException("Error accessing " + file.nn.getPath, ioe)

    private class LazyEntry(name: String, time: Long, size: Int, parent: DirEntry) extends Entry(name, parent):
        override def lastModified: Long = time  # could be stale

        override def input: InputStream =
            zipFile = openZipFile()
            entry = zipFile.getEntry(name)  # with `-release`, returns the correct version under META-INF/versions
            val `delegate` = zipFile.getInputStream(entry)
            new FilterInputStream(`delegate`):
                override def close(): Unit = zipFile.close()

    # keeps a file handle open to ZipFile, which forbids file mutation
    # on Windows, and leaks memory on all OS (typically by stopping
    # classloaders from being garbage collected). But is slightly
    # faster than LazyEntry.
    private class LeakyEntry(zipFile: ZipFile, zipEntry: ZipEntry, parent: DirEntry) extends Entry(zipEntry.getName, parent):
        override def lastModified: Long = zipEntry.getTime
        override def input: InputStream = zipFile.getInputStream(zipEntry)

    private lazy val (root: DirEntry, allDirs: collection.Map[String, DirEntry]) =
        root = new DirEntry("/", None)
        dirs = mutable.Map[String, DirEntry](("/", root))
        zipFile = openZipFile()
        entries = zipFile.entries()
        try:
            while (entries.hasMoreElements):
                zipEntry = entries.nextElement
                if (not zipEntry.getName.startsWith("META-INF/versions/")):
                    zipEntryVersioned =
                        if (release != ""):
                            # JARFile will return the entry for the corresponding release-dependent version here under META-INF/versions
                            zipFile.getEntry(zipEntry.getName)
                        else: zipEntry

                    if (not zipEntry.isDirectory):
                        dir = getDir(dirs, zipEntry)

                        f =
                            if (ZipArchive.closeZipFile):
                                new LazyEntry(zipEntry.getName(), zipEntry.getTime(), zipEntry.getSize().toInt, dir)
                            else: new LeakyEntry(zipFile, zipEntryVersioned, dir)

                        dir.entries(f.name) := f
        finally: if (ZipArchive.closeZipFile): zipFile.close() else: closeables ::= zipFile
        (root, dirs)
    override def iterator: Iterator[Entry] = root.iterator

    override def lookupName(name: String, directory: Boolean): AbstractFile | Null =
        if name == "": allDirs("/")
        else if directory: allDirs.get(name + "/").orNull
        else: root.lookupName(name, False)

    override def name: String = jpath.getFileName.toString
    override def path: String = jpath.toString
    override def input: InputStream = Files.newInputStream(jpath)
    override def lastModified: Long = Files.getLastModifiedTime(jpath).toMillis
    override def canEqual(other: Any): Boolean = other.isInstanceOf[FileZipArchive]
    override def hashCode(): Int = jpath.hashCode

    override def equals(that: Any): Boolean =
        match that:
        case (x: FileZipArchive): jpath.toAbsolutePath == x.jpath.toAbsolutePath
        case _: False

    private var closeables: List[java.io.Closeable] := Nil

    override def close(): Unit =
        closeables.foreach(_.close)
        closeables := Nil
