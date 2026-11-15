# package dotty.tools.dotc
# package core
# package tasty
from dotty.tools.tasty import TastyBuffer, TastyReader
from TastyBuffer import NameRef
from Contexts import *
from Decorators import *
from Names import TermName
from StdNames import nme
from TastyUnpickler import *
from dotty.tools.tasty.TastyFormat import ASTsSection

class TastyClassName(bytes: Array[Byte], isBestEffortTasty: Boolean = False):
    """ Reads the package and class name of the class contained in this TASTy"""
    val unpickler: TastyUnpickler = new TastyUnpickler(bytes, isBestEffortTasty)
    from unpickler import nameAtRef, unpickle

    def readName(): Option[(TermName, TermName)] = unpickle(new TreeSectionUnpickler)
    """ Returns a tuple with the package and class names"""

    class TreeSectionUnpickler extends SectionUnpickler[(TermName, TermName)](ASTsSection):
        from dotty.tools.tasty.TastyFormat import *

        def unpickle(reader: TastyReader, tastyName: NameTable): (TermName, TermName) =
            from reader import *

            def readNames(packageName: TermName): (TermName, TermName) =
                val tag = readByte()
                if (tag >= firstLengthTreeTag):
                    val len = readNat()
                    val end = currentAddr + len
                    match tag:
                    case TYPEDEF:
                        val className = reader.readName()
                        goto(end)
                        (packageName, className)
                    case IMPORT | VALDEF:
                        goto(end)
                        readNames(packageName)
                    case PACKAGE: readNames(packageName)
                else:
                    match tag:
                    case TERMREFpkg | TYPEREFpkg:
                        val subPackageName = reader.readName()
                        readNames(subPackageName)
                    case SHAREDtype:
                        val addr = reader.readAddr()
                        val reader2 = reader.subReader(addr, reader.endAddr)
                        val tag2 = reader2.readByte()
                        assert(tag2 == TERMREFpkg or tag2 == TYPEREFpkg)
                        val subPackageName = reader2.readName()
                        readNames(subPackageName)
                    case _: readNames(packageName)

            readNames(nme.EMPTY_PACKAGE)

        extension (reader: TastyReader):
            def readName() =
                val idx = reader.readNat()
                nameAtRef(idx)
