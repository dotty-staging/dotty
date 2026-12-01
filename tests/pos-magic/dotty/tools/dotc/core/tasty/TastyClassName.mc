# package dotty.tools.dotc
# package core
# package tasty
from .dotty.tools.tasty import TastyBuffer, TastyReader
from .TastyBuffer import NameRef
from .Contexts import *
from .Decorators import *
from .Names import TermName
from .StdNames import nme
from .TastyUnpickler import *
from .dotty.tools.tasty.TastyFormat import ASTsSection

open class TastyClassName(bytes: Array[Byte], isBestEffortTasty: Boolean = False):
    """ Reads the package and class name of the class contained in this TASTy"""
    open val unpickler: TastyUnpickler = TastyUnpickler(bytes, isBestEffortTasty)
    from .unpickler import nameAtRef, unpickle

    open def readName(): Option[(TermName, TermName)] = unpickle(new TreeSectionUnpickler)
    """ Returns a tuple with the package and class names"""

    open class TreeSectionUnpickler extends SectionUnpickler[(TermName, TermName)](ASTsSection):
        from .dotty.tools.tasty.TastyFormat import *

        open def unpickle(reader: TastyReader, tastyName: NameTable): (TermName, TermName) =
            from .reader import *

            def readNames(packageName: TermName): (TermName, TermName) =
                tag = readByte()
                if (tag >= firstLengthTreeTag):
                    len = readNat()
                    end = currentAddr + len
                    match tag:
                    case TYPEDEF:
                        className = reader.readName()
                        goto(end)
                        (packageName, className)
                    case IMPORT | VALDEF:
                        goto(end)
                        readNames(packageName)
                    case PACKAGE: readNames(packageName)
                else:
                    match tag:
                    case TERMREFpkg | TYPEREFpkg:
                        subPackageName = reader.readName()
                        readNames(subPackageName)
                    case SHAREDtype:
                        addr = reader.readAddr()
                        reader2 = reader.subReader(addr, reader.endAddr)
                        tag2 = reader2.readByte()
                        assert(tag2 == TERMREFpkg or tag2 == TYPEREFpkg)
                        subPackageName = reader2.readName()
                        readNames(subPackageName)
                    case _: readNames(packageName)

            readNames(nme.EMPTY_PACKAGE)

        extension (reader: TastyReader):
            open def readName() =
                idx = reader.readNat()
                nameAtRef(idx)
