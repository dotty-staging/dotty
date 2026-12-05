# package dotty.tools.dotc.core.tasty
from .dotty.tools.tasty import TastyBuffer
from .collection import mutable
from java.util import Arrays

class ScratchData:
    var delta := new Array[Int](0)
    var delta1 := new Array[Int](0)
    val positionBuffer = new TastyBuffer(5000)
    val pickledIndices = new mutable.BitSet
    val commentBuffer = new TastyBuffer(5000)
    val attributeBuffer = new TastyBuffer(32)

    open def reset() =
        assert(delta is not delta1)
        assert(delta.length == delta1.length)
        positionBuffer.reset()
        pickledIndices.clear()
        commentBuffer.reset()
        attributeBuffer.reset()
