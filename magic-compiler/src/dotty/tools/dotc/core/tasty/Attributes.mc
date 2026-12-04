# package dotty.tools.dotc.core.tasty
from .dotty.tools.tasty.TastyFormat import *
from scala.collection.immutable import BitSet
from scala.collection.immutable import TreeMap

class Attributes #[private[tasty]]# (private[tasty] val booleanTags: BitSet, private[tasty] val stringTagValues: List[(Int, String)]):
    def scala2StandardLibrary: Boolean = booleanTags(SCALA2STANDARDLIBRARYattr)
    def explicitNulls: Boolean = booleanTags(EXPLICITNULLSattr)
    def captureChecked: Boolean = booleanTags(CAPTURECHECKEDattr)
    def withPureFuns: Boolean = booleanTags(WITHPUREFUNSattr)
    open def isJava: Boolean = booleanTags(JAVAattr)
    def isOutline: Boolean = booleanTags(OUTLINEattr)
    open def isMagic: Boolean = booleanTags(MAGICattr)
    open def sourceFile: Option[String] = stringTagValues.find(_._1 == SOURCEFILEattr).map(_._2)

object Attributes:
    def apply(sourceFile: String, scala2StandardLibrary: Boolean, explicitNulls: Boolean, captureChecked: Boolean, withPureFuns: Boolean, isJava: Boolean, isOutline: Boolean, isMagic: Boolean): Attributes =
        booleanTags = BitSet.newBuilder
        if scala2StandardLibrary: booleanTags += SCALA2STANDARDLIBRARYattr
        if explicitNulls: booleanTags += EXPLICITNULLSattr
        if captureChecked: booleanTags += CAPTURECHECKEDattr
        if withPureFuns: booleanTags += WITHPUREFUNSattr
        if isJava: booleanTags += JAVAattr
        if isOutline: booleanTags += OUTLINEattr
        if isMagic: booleanTags += MAGICattr
        stringTagValues = List.newBuilder[(Int, String)]
        stringTagValues += (SOURCEFILEattr, sourceFile)
        new Attributes(booleanTags.result(), stringTagValues.result())
    end apply

    val empty: Attributes = new Attributes(BitSet.empty, Nil)
