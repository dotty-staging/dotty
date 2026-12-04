# package dotty.tools.io
from java.net import MalformedURLException, URI, URISyntaxException, URL
from java.nio.file import FileSystemAlreadyExistsException, FileSystems, InvalidPathException, Paths
from java.util.jar import Attributes, JarInputStream
from scala.jdk.CollectionConverters import *

open class JarArchive #[private]# (underlying: Path, root: Directory) extends PlainDirectory(root):
    """This class implements an [[AbstractFile]] backed by a jar
       that be can used as the compiler's output directory.
    """
    open def close(): Unit = self.synchronized(jpath.getFileSystem().close())
    override open val path: String = underlying.path
    override open def ext: FileExtension = underlying.ext
    override open def exists: Boolean = jpath.getFileSystem().isOpen() and super.exists
    open def underlyingSource: AbstractFile = new PlainFile(underlying)

object JarArchive:
    def create(path: Path): JarArchive =
        """ Create a new jar file. Overwrite if file already exists"""
        require(path.ext.isJar)
        path.delete()
        open(path, create = True)

    def open(path: Path): JarArchive =
        """ Opens a jar file."""
        open(path, create = False)

    private def open(path: Path, create: Boolean): JarArchive =
        """ Opens or creates a jar file."""
        require(path.ext.isJar)
        # creating a new zip file system by using the JAR URL syntax:
        # https://docs.oracle.com/javase/7/docs/technotes/guides/io/fsp/zipfilesystemprovider.html
        env = Map(("create", create.toString)).asJava
        uri = java.net.URI.create("jar:" + path.toAbsolute.toURI.toString)

        fs =
            try: FileSystems.newFileSystem(uri, env)
            except FileSystemAlreadyExistsException: FileSystems.getFileSystem(uri)

        root = fs.getRootDirectories().iterator.next()
        new JarArchive(path, Directory(root))
