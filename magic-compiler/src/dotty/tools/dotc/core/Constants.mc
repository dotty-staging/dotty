# package dotty.tools
# package dotc
# package core
from .Types import *
from .Symbols import *
from .Contexts import *
from .NullOpsDecorator import stripNull
from .printing import Printer
from .printing.Texts import Text

object Constants:
    inline val NoTag = 0
    inline val UnitTag = 1
    inline val BooleanTag = 2
    inline val ByteTag = 3
    inline val ShortTag = 4
    inline val CharTag = 5
    inline val IntTag = 6
    inline val LongTag = 7
    inline val FloatTag = 8
    inline val DoubleTag = 9
    inline val StringTag = 10
    inline val NullTag = 11
    inline val ClazzTag = 12

    open class Constant(open val value: Any, open val tag: Int) extends printing.Showable, Product1[Any]:
        from java.lang.Double import doubleToRawLongBits
        from java.lang.Float import floatToRawIntBits

        open def isByteRange: Boolean =
            isIntRange and Byte.MinValue <= intValue and intValue <= Byte.MaxValue

        open def isShortRange: Boolean =
            isIntRange and Short.MinValue <= intValue and intValue <= Short.MaxValue

        open def isCharRange: Boolean =
            isIntRange and Char.MinValue <= intValue and intValue <= Char.MaxValue

        open def isIntRange: Boolean = ByteTag <= tag and tag <= IntTag
        open def isLongRange: Boolean = ByteTag <= tag and tag <= LongTag
        open def isFloatRange: Boolean = ByteTag <= tag and tag <= FloatTag
        open def isNumeric: Boolean = ByteTag <= tag and tag <= DoubleTag
        open def isAnyVal: Boolean = UnitTag <= tag and tag <= DoubleTag

        open def tpe(using Context): Type =
            match tag:
            case UnitTag: defn.UnitType
            case BooleanTag: defn.BooleanType
            case ByteTag: defn.ByteType
            case ShortTag: defn.ShortType
            case CharTag: defn.CharType
            case IntTag: defn.IntType
            case LongTag: defn.LongType
            case FloatTag: defn.FloatType
            case DoubleTag: defn.DoubleType
            case StringTag: defn.StringType
            case NullTag: defn.NullType
            case ClazzTag: defn.ClassType(typeValue)

        override open def equals(other: Any): Boolean =
            """ We need the equals method to take account of tags as well as values."""
            match other:
            case (that: Constant): self.tag == that.tag and equalHashValue == that.equalHashValue
            case _: False

        open def isNaN: Boolean =
            match value:
            case (f: Float): f.isNaN
            case (d: Double): d.isNaN
            case _: False

        open def booleanValue: Boolean =
            if (tag == BooleanTag): value.asInstanceOf[Boolean]
            else: raise new Error("value " + value + " is not a boolean")

        open def byteValue: Byte =
            match tag:
            case ByteTag: value.asInstanceOf[Byte]
            case ShortTag: value.asInstanceOf[Short].toByte
            case CharTag: value.asInstanceOf[Char].toByte
            case IntTag: value.asInstanceOf[Int].toByte
            case LongTag: value.asInstanceOf[Long].toByte
            case FloatTag: value.asInstanceOf[Float].toByte
            case DoubleTag: value.asInstanceOf[Double].toByte
            case _: raise new Error("value " + value + " is not a Byte")

        open def shortValue: Short =
            match tag:
            case ByteTag: value.asInstanceOf[Byte].toShort
            case ShortTag: value.asInstanceOf[Short]
            case CharTag: value.asInstanceOf[Char].toShort
            case IntTag: value.asInstanceOf[Int].toShort
            case LongTag: value.asInstanceOf[Long].toShort
            case FloatTag: value.asInstanceOf[Float].toShort
            case DoubleTag: value.asInstanceOf[Double].toShort
            case _: raise new Error("value " + value + " is not a Short")

        open def charValue: Char =
            match tag:
            case ByteTag: value.asInstanceOf[Byte].toChar
            case ShortTag: value.asInstanceOf[Short].toChar
            case CharTag: value.asInstanceOf[Char]
            case IntTag: value.asInstanceOf[Int].toChar
            case LongTag: value.asInstanceOf[Long].toChar
            case FloatTag: value.asInstanceOf[Float].toChar
            case DoubleTag: value.asInstanceOf[Double].toChar
            case _: raise new Error("value " + value + " is not a Char")

        open def intValue: Int =
            match tag:
            case ByteTag: value.asInstanceOf[Byte].toInt
            case ShortTag: value.asInstanceOf[Short].toInt
            case CharTag: value.asInstanceOf[Char].toInt
            case IntTag: value.asInstanceOf[Int]
            case LongTag: value.asInstanceOf[Long].toInt
            case FloatTag: value.asInstanceOf[Float].toInt
            case DoubleTag: value.asInstanceOf[Double].toInt
            case _: raise new Error("value " + value + " is not an Int")

        open def longValue: Long =
            match tag:
            case ByteTag: value.asInstanceOf[Byte].toLong
            case ShortTag: value.asInstanceOf[Short].toLong
            case CharTag: value.asInstanceOf[Char].toLong
            case IntTag: value.asInstanceOf[Int].toLong
            case LongTag: value.asInstanceOf[Long]
            case FloatTag: value.asInstanceOf[Float].toLong
            case DoubleTag: value.asInstanceOf[Double].toLong
            case _: raise new Error("value " + value + " is not a Long")

        open def floatValue: Float =
            match tag:
            case ByteTag: value.asInstanceOf[Byte].toFloat
            case ShortTag: value.asInstanceOf[Short].toFloat
            case CharTag: value.asInstanceOf[Char].toFloat
            case IntTag: value.asInstanceOf[Int].toFloat
            case LongTag: value.asInstanceOf[Long].toFloat
            case FloatTag: value.asInstanceOf[Float]
            case DoubleTag: value.asInstanceOf[Double].toFloat
            case _: raise new Error("value " + value + " is not a Float")

        open def doubleValue: Double =
            match tag:
            case ByteTag: value.asInstanceOf[Byte].toDouble
            case ShortTag: value.asInstanceOf[Short].toDouble
            case CharTag: value.asInstanceOf[Char].toDouble
            case IntTag: value.asInstanceOf[Int].toDouble
            case LongTag: value.asInstanceOf[Long].toDouble
            case FloatTag: value.asInstanceOf[Float].toDouble
            case DoubleTag: value.asInstanceOf[Double]
            case _: raise new Error("value " + value + " is not a Double")

        open def convertTo(pt: Type)(using Context): Constant | Null =
            """ Convert constant value to conform to given type."""
            def classBound(pt: Type): Type =
                match pt.dealias.stripTypeVar.stripNull():
                case (tref: TypeRef) if not tref.symbol.isClass and tref.info.exists:
                    classBound(tref.info.bounds.lo)
                case (param: TypeParamRef):
                    match ctx.typerState.constraint.entry(param):
                    case TypeBounds(lo, hi): if (hi.classSymbol.isPrimitiveValueClass): hi else: classBound(lo)  #constrain further with high bound
                    case NoType: classBound(param.binder.paramInfos(param.paramNum).lo)
                    case inst: classBound(inst)
                case pt: pt

            match pt:
            case ConstantType(value) if value == self: self
            case (_: SingletonType): None
            case _:
                target = classBound(pt).typeSymbol
                if (target == tpe.typeSymbol): self
                else if ((target == defn.ByteClass) and isByteRange): Constant(byteValue)
                else if (target == defn.ShortClass and isShortRange): Constant(shortValue)
                else if (target == defn.CharClass and isCharRange): Constant(charValue)
                else if (target == defn.IntClass and isIntRange): Constant(intValue)
                else if (target == defn.LongClass and isLongRange): Constant(longValue)
                else if (target == defn.FloatClass and isFloatRange): Constant(floatValue)
                else if (target == defn.DoubleClass and isNumeric): Constant(doubleValue)
                else: None

        open def stringValue: String = value.toString
        open def toText(printer: Printer): Text = printer.toText(self)
        open def typeValue: Type = value.asInstanceOf[Type]

        private def equalHashValue: Any =
            """Consider two `NaN`s to be identical, despite non-equality
               Consider -0d to be distinct from 0d, despite equality

               We use the raw versions (i.e. `floatToRawIntBits` rather than `floatToIntBits`)
               to avoid treating different encodings of `NaN` as the same constant.
               You probably can't express different `NaN` varieties as compile time
               constants in regular Scala code, but it is conceivable that you could
               conjure them with a macro.
            """
            match value:
            case (f: Float): floatToRawIntBits(f)
            case (d: Double): doubleToRawLongBits(d)
            case v: v

        override open def hashCode: Int =
            from scala.util.hashing.MurmurHash3 import *
            seed = 17
            var h := seed
            h := mix(h, tag.`##`)  # include tag in the hash, otherwise 0, 0d, 0L, 0f collide.
            h := mix(h, equalHashValue.`##`)
            finalizeHash(h, length = 2)

        override open def toString: String = s"Constant({value})"
        open def canEqual(x: Any): Boolean = True
        open def get: Any = value
        open def isEmpty: Boolean = False
        open def _1: Any = value

    object Constant:
        trait ValueToConstant[-T]:
            def apply(value: T): Constant

        object ValueToConstant:
            witness object given_ValueToConstant_Null extends ValueToConstant[Null]:
                def apply(value: Null): Constant = new Constant(value, NullTag)

            witness object given_ValueToConstant_Unit extends ValueToConstant[Unit]:
                def apply(value: Unit): Constant = new Constant(value, UnitTag)

            witness object given_ValueToConstant_Boolean extends ValueToConstant[Boolean]:
                def apply(value: Boolean): Constant = new Constant(value, BooleanTag)

            witness object given_ValueToConstant_Byte extends ValueToConstant[Byte]:
                def apply(value: Byte): Constant = new Constant(value, ByteTag)

            witness object given_ValueToConstant_Short extends ValueToConstant[Short]:
                def apply(value: Short): Constant = new Constant(value, ShortTag)

            witness object given_ValueToConstant_Int extends ValueToConstant[Int]:
                def apply(value: Int): Constant = new Constant(value, IntTag)

            witness object given_ValueToConstant_Long extends ValueToConstant[Long]:
                def apply(value: Long): Constant = new Constant(value, LongTag)

            witness object given_ValueToConstant_Float extends ValueToConstant[Float]:
                def apply(value: Float): Constant = new Constant(value, FloatTag)

            witness object given_ValueToConstant_Double extends ValueToConstant[Double]:
                def apply(value: Double): Constant = new Constant(value, DoubleTag)

            witness object given_ValueToConstant_String extends ValueToConstant[String]:
                def apply(value: String): Constant = new Constant(value, StringTag)

            witness object given_ValueToConstant_Char extends ValueToConstant[Char]:
                def apply(value: Char): Constant = new Constant(value, CharTag)

            witness object given_ValueToConstant_Type extends ValueToConstant[Type]:
                def apply(value: Type): Constant = new Constant(value, ClazzTag)

        def fromValue[T](value: T)(using valueToConstant: ValueToConstant[T]): Constant =
            valueToConstant(value)

        def apply(x: Null): Constant = new Constant(x, NullTag)
        def apply(x: Unit): Constant = new Constant(x, UnitTag)
        def apply(x: Boolean): Constant = new Constant(x, BooleanTag)
        def apply(x: Byte): Constant = new Constant(x, ByteTag)
        def apply(x: Short): Constant = new Constant(x, ShortTag)
        def apply(x: Int): Constant = new Constant(x, IntTag)
        def apply(x: Long): Constant = new Constant(x, LongTag)
        def apply(x: Float): Constant = new Constant(x, FloatTag)
        def apply(x: Double): Constant = new Constant(x, DoubleTag)
        def apply(x: String): Constant = new Constant(x, StringTag)
        def apply(x: Char): Constant = new Constant(x, CharTag)
        def apply(x: Type): Constant = new Constant(x, ClazzTag)
        def unapply(c: Constant): Constant = c
