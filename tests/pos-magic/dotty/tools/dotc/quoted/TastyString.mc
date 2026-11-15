# package dotty.tools.dotc.quoted
from java.io import ByteArrayInputStream, SequenceInputStream
from java.nio.charset import StandardCharsets
from java.util import Base64
from scala.jdk.CollectionConverters import *

object TastyString:
    """ Utils for String representation of TASTY"""
    # Max size of a string literal in the bytecode
    private inline val maxStringSize = 65535

    def pickle(bytes: Array[Byte]): List[String] =
        """ Encode TASTY bytes into a List of String"""
        val str = Base64.getEncoder().encodeToString(bytes)
        str.toSeq.sliding(maxStringSize, maxStringSize).map(_.unwrap).toList

    def unpickle(strings: List[String]): Array[Byte] =
        """ Decode the List of Strings into TASTY bytes"""
        val stream =
            new SequenceInputStream(strings.map(s => new ByteArrayInputStream(s.getBytes(StandardCharsets.UTF_8))).iterator.asJavaEnumeration)

        val result = Base64.getDecoder().wrap(stream)
        try: result.readAllBytes()
        finally: result.close()

    def unpickle(string: String): Array[Byte] = Base64.getDecoder().decode(string)
    """ Decode the Strings into TASTY bytes"""
