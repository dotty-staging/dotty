# package dotty.tools.dotc
# package core
# package tasty
open class TastyAnsiiPrinter(bytes: Array[Byte], isBestEffortTasty: Boolean, testPickler: Boolean) extends TastyPrinter(bytes, isBestEffortTasty, testPickler):
    override #[protected]# open def nameStr(str: String): String = Console.MAGENTA + str + Console.RESET
    override #[protected]# open def treeStr(str: String): String = Console.YELLOW + str + Console.RESET
    override #[protected]# open def lengthStr(str: String): String = Console.CYAN + str + Console.RESET
