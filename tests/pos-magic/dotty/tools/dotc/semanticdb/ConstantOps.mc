# package dotty.tools
# package dotc
# package semanticdb
from .dotty.tools.dotc import semanticdb as s
from .core.Contexts import Context
from .core.Constants import *

private[semanticdb] object ConstantOps:
    extension (const: Constant):
        def toSemanticConst(using Context): s.Constant =
            match const.tag:
            case UnitTag: s.UnitConstant()
            case BooleanTag: s.BooleanConstant(const.booleanValue)
            case ByteTag: s.ByteConstant(const.byteValue)
            case ShortTag: s.ShortConstant(const.shortValue)
            case CharTag: s.CharConstant(const.charValue)
            case IntTag: s.IntConstant(const.intValue)
            case LongTag: s.LongConstant(const.longValue)
            case FloatTag: s.FloatConstant(const.floatValue)
            case DoubleTag: s.DoubleConstant(const.doubleValue)
            case StringTag: s.StringConstant(const.stringValue)
            case NullTag: s.NullConstant()
            case _: raise new Error(s"Constant {const} can't be converted to Semanticdb Constant.")
