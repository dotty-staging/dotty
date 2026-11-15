#[ NSC -- new Scala compiler
 * Copyright 2005-2013 LAMP/EPFL
 * @author  Martin Odersky
]#

# package dotty.tools.io
from java.io import ByteArrayInputStream, ByteArrayOutputStream, InputStream, OutputStream
from java.net import URI

class VirtualFile(override val path: String, initialContents: Array[Byte]) extends AbstractFile:
    """ This class implements an in-memory file.

        @author  Philippe Altherr
        @version 1.0, 23/03/2004

        ''Note:  This library is considered experimental and should not be used unless you know what you are doing.''
    """
    private var content := initialContents

    override val name: String =
        # We support fake names like `<example>` and `"example"` even on Windows where Path.of would throw.
        # TODO: Proper path support for VirtualFile, should be integrated with VirtualDirectory...
        if path.startsWith("<") or path.startsWith("\""): path
        else:
            val fileName = java.nio.file.Path.of(path).getFileName
            if fileName == None: "" else: fileName.toString

    # For compatibility, until we remove `AbstractFile.jpath`.
    override def jpath: JPath | Null =
        try: java.nio.file.Path.of(path)
        except Exception: None

    override def exists: Boolean = True
    """ Always returns true, even if jpath is a non-existing file."""

    override def input: InputStream = new ByteArrayInputStream(content)

    override def output: OutputStream =
        new ByteArrayOutputStream():
            override def close(): Unit =
                super.close()
                content := toByteArray()

    override def isDirectory: Boolean = False
    """ Is this abstract file a directory?"""

    override def isVirtual: Boolean = True
    """ @inheritdoc"""

    override def lastModified: Long = 0
    override def iterator: Iterator[AbstractFile] = unsupported()
    override def lookupName(name: String, directory: Boolean): AbstractFile | Null = unsupported()
