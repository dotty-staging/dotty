# package dotty.tools.dotc.core.tasty
from dotty.tools.dotc.ast import tpd, untpd
from dotty.tools.tasty import TastyBuffer
from dotty.tools.tasty.TastyFormat import *

object AttributePickler:
    def pickleAttributes(attributes: Attributes, pickler: TastyPickler, buf: TastyBuffer): Unit =
        pickler.newSection(AttributesSection, buf)
        var lastTag := -1

        def assertTagOrder(tag: Int): Unit =
            assert(tag != lastTag, s"duplicate attribute tag: {tag}")
            assert(tag > lastTag, s"attribute tags are not ordered: {tag} after {lastTag}")
            lastTag := tag

        for tag in attributes.booleanTags:
            assert(isBooleanAttrTag(tag), "Not a boolean attribute tag: " + tag)
            assertTagOrder(tag)
            buf.writeByte(tag)
        assert(attributes.stringTagValues.exists(_._1 == SOURCEFILEattr))
        for (tag, value) in attributes.stringTagValues:
            assert(isStringAttrTag(tag), "Not a string attribute tag: " + tag)
            assertTagOrder(tag)
            val utf8Ref = pickler.nameBuffer.utf8Index(value)
            buf.writeByte(tag)
            buf.writeNat(utf8Ref.index)
    end pickleAttributes
end AttributePickler
