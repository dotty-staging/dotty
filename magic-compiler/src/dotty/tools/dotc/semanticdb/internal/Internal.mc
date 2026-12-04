# package dotty.tools.dotc.semanticdb.internal
from java.io import IOException
from java.io import OutputStream
from java.nio import ByteBuffer
from java.nio.charset import StandardCharsets
from .SemanticdbOutputStream import *

object Internal:
    val EMPTY_BYTE_ARRAY: Array[Byte] = Array()
