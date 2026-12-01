# package dotty.tools.dotc.core.tasty
from .dotty.tools.tasty import TastyBuffer
from .collection import mutable
from java.util import Arrays

open class ScratchData:
    var delta := new Array[Int](0)
    var delta1 := new Array[Int](0)
    open val positionBuffer = new TastyBuffer(5000)
    open val pickledIndices = new mutable.BitSet
    open val commentBuffer = new TastyBuffer(5000)
    open val attributeBuffer = new TastyBuffer(32)

    open def reset() =
        assert(delta `ne` delta1)
        assert(delta.length == delta1.length)
        positionBuffer.reset()
        pickledIndices.clear()
        commentBuffer.reset()
        attributeBuffer.reset()
