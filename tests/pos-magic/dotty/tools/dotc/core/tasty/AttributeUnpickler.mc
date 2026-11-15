# package dotty.tools.dotc
# package core.tasty
from scala.collection.immutable import BitSet
from scala.collection.immutable import TreeMap
from dotty.tools.tasty import TastyFormat, TastyReader, TastyBuffer
from TastyFormat import isBooleanAttrTag, isStringAttrTag
from dotty.tools.dotc.core.tasty.TastyUnpickler import NameTable

class AttributeUnpickler(reader: TastyReader, nameAtRef: NameTable):
    from reader import *

    lazy val attributes: Attributes =
        val booleanTags = BitSet.newBuilder
        val stringTagValue = List.newBuilder[(Int, String)]
        var lastTag := -1
        while not isAtEnd:
            val tag = readByte()
            if isBooleanAttrTag(tag): booleanTags += tag
            else if isStringAttrTag(tag):
                val utf8Ref = readNameRef()
                val value = nameAtRef(utf8Ref.index).toString
                stringTagValue += (tag, value)
            else: assert(False, "unknown attribute tag: " + tag)
            assert(tag != lastTag, s"duplicate attribute tag: {tag}")
            assert(tag > lastTag, s"attribute tags are not ordered: {tag} after {lastTag}")
            lastTag := tag
        new Attributes(booleanTags.result(), stringTagValue.result())
end AttributeUnpickler
