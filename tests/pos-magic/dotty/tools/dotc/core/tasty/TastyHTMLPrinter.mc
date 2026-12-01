# package dotty.tools.dotc
# package core
# package tasty
open class TastyHTMLPrinter(bytes: Array[Byte]) extends TastyPrinter(bytes, isBestEffortTasty = False, testPickler = False):
    override #[protected]# open def nameStr(str: String): String = s"<span class='name'>{str}</span>"
    override #[protected]# open def treeStr(str: String): String = s"<span class='tree'>{str}</span>"

    override #[protected]# open def lengthStr(str: String): String =
        s"<span class='length'>{str}</span>"
