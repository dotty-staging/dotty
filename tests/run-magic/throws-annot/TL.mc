from java.io import IOException

object TL:
    """ Test the top-level mirror that is has the annotations."""
    @throws(classOf[IOException]) def read(): Int = 0
    @throws(classOf[ClassCastException]) @throws(classOf[IOException]) def readWith2(): Int = 0

    @throws(classOf[IOException]) @Deprecated @throws(classOf[NullPointerException]) def readMixed(): Int =
        0

    @Deprecated @throws(classOf[IOException]) @throws(classOf[NullPointerException]) def readMixed2(): Int =
        0

    @Deprecated def readNoEx(): Int = 0
