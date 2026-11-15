# package dotty.tools.dotc.semanticdb
from java.nio.file import *
from scala.jdk.CollectionConverters import *

private[semanticdb] object Tools:
    def mkURIstring(path: Path): String =
        """ Converts a Path to a String that is URI encoded, without forcing absolute paths."""
        # Calling `.toUri` on a relative path will convert it to absolute. Iteration through its parts instead preserves
        # the resulting URI as relative.
        # To prevent colon `:` from being treated as a scheme separator, prepend a slash `/` to each part to trick the URI
        # parser into treating it as an absolute path, and then strip the spurious leading slash from the final result.
        val uriParts = [new java.net.URI(None, None, "/" + part.toString, None) for part in path.asScala]
        uriParts.mkString.stripPrefix("/")
