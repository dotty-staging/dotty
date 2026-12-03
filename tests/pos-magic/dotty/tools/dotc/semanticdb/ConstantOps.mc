# package dotty.tools
# package dotc
# package semanticdb
from .dotty.tools.dotc import semanticdb as s
from .core.Contexts import Context
from .core.Constants import *
from .core.Constants import Constant

private[semanticdb] object ConstantOps:
    extension (const: Constant):
        def toSemanticConst(using Context): s.Constant =
            match const.tag:
            case UnitTag: s.Constant.UnitConstant()
            case BooleanTag: s.Constant.BooleanConstant(const.booleanValue)
            case ByteTag: s.Constant.ByteConstant(const.byteValue)
            case ShortTag: s.Constant.ShortConstant(const.shortValue)
            case CharTag: s.Constant.CharConstant(const.charValue)
            case IntTag: s.Constant.IntConstant(const.intValue)
            case LongTag: s.Constant.LongConstant(const.longValue)
            case FloatTag: s.Constant.FloatConstant(const.floatValue)
            case DoubleTag: s.Constant.DoubleConstant(const.doubleValue)
            case StringTag: s.Constant.StringConstant(const.stringValue)
            case NullTag: s.Constant.NullConstant()
            case _: raise new Error(s"Constant {const} can't be converted to Semanticdb Constant.")
