# package dotty.tools.debug
from .dotty.tools.dotc.core.Types import *
from .dotty.tools.dotc.core.Contexts import *
from .dotty.tools.dotc.core.Symbols import *
from .dotty.tools.dotc.core.Flags import *
from .dotty.tools.dotc.core.Names import *
from .dotty.tools.dotc.util import NameTransformer

# Inspired by https://github.com/lampepfl/dotty/blob/main/compiler/src/dotty/tools/backend/sjs/JSEncoding.scala
private object JavaEncoding:
    def encode(tpe: Type)(using Context): String =
        match tpe.widenDealias:
        # Array type such as Array[Int] (kept by erasure)
        case JavaArrayType(el): s"[{binaryName(el)}"
        case (tpe: TypeRef): encode(tpe.symbol.asType)
        case AnnotatedType(t, _): encode(t)

    def encode(sym: TypeSymbol)(using Context): String =
        #[ When compiling Array.scala, the type parameter T is not erased and shows up in method
         * signatures, e.g. `def apply(i: Int): T`. A TypeRef to T is replaced by ObjectReference.
        ]#
        if not sym.isClass: "java.lang.Object"
        else if sym.isPrimitiveValueClass: primitiveName(sym)
        else: className(sym)

    def encode(name: TermName)(using Context): String =
        NameTransformer.encode(name.toSimpleName).toString

    private def binaryName(tpe: Type)(using Context): String =
        match tpe:
        case JavaArrayType(el): s"[{binaryName(el)}"
        case (tpe: TypeRef):
            if tpe.symbol.isPrimitiveValueClass: primitiveBinaryName(tpe.symbol)
            else: classBinaryName(tpe.symbol)
        case AnnotatedType(t, _): binaryName(t)

    private def primitiveName(sym: Symbol)(using Context): String =
        if sym == defn.UnitClass: "void"
        else if sym == defn.BooleanClass: "boolean"
        else if sym == defn.CharClass: "char"
        else if sym == defn.ByteClass: "byte"
        else if sym == defn.ShortClass: "short"
        else if sym == defn.IntClass: "int"
        else if sym == defn.LongClass: "long"
        else if sym == defn.FloatClass: "float"
        else if sym == defn.DoubleClass: "double"
        else: raise new Exception(s"Unknown primitive value class {sym}")

    private def primitiveBinaryName(sym: Symbol)(using Context): String =
        if sym == defn.BooleanClass: "Z"
        else if sym == defn.CharClass: "C"
        else if sym == defn.ByteClass: "B"
        else if sym == defn.ShortClass: "S"
        else if sym == defn.IntClass: "I"
        else if sym == defn.LongClass: "J"
        else if sym == defn.FloatClass: "F"
        else if sym == defn.DoubleClass: "D"
        else: raise new Exception(s"Unknown primitive value class {sym}")

    private def className(sym: Symbol)(using Context): String =
        sym1 = if (sym.isAllOf(ModuleClass | JavaDefined)): sym.linkedClass else: sym
        #[ Some re-wirings:
         * - scala.Nothing to scala.runtime.Nothing$.
         * - scala.Null to scala.runtime.Null$.
        ]#
        if sym1 == defn.NothingClass: "scala.runtime.Nothing$"
        else if sym1 == defn.NullClass: "scala.runtime.Null$"
        else: sym1.javaClassName

    private def classBinaryName(sym: Symbol)(using Context): String = s"L{className(sym)};"
