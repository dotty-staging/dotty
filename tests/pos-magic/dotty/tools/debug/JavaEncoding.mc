# package dotty.tools.debug
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.Names import *
import dotty.tools.dotc.util.NameTransformer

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
        elif sym.isPrimitiveValueClass: primitiveName(sym)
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
        elif sym == defn.BooleanClass: "boolean"
        elif sym == defn.CharClass: "char"
        elif sym == defn.ByteClass: "byte"
        elif sym == defn.ShortClass: "short"
        elif sym == defn.IntClass: "int"
        elif sym == defn.LongClass: "long"
        elif sym == defn.FloatClass: "float"
        elif sym == defn.DoubleClass: "double"
        else: raise new Exception(s"Unknown primitive value class {sym}")

    private def primitiveBinaryName(sym: Symbol)(using Context): String =
        if sym == defn.BooleanClass: "Z"
        elif sym == defn.CharClass: "C"
        elif sym == defn.ByteClass: "B"
        elif sym == defn.ShortClass: "S"
        elif sym == defn.IntClass: "I"
        elif sym == defn.LongClass: "J"
        elif sym == defn.FloatClass: "F"
        elif sym == defn.DoubleClass: "D"
        else: raise new Exception(s"Unknown primitive value class {sym}")

    private def className(sym: Symbol)(using Context): String =
        val sym1 = if (sym.isAllOf(ModuleClass | JavaDefined)): sym.linkedClass else: sym
        #[ Some re-wirings:
         * - scala.Nothing to scala.runtime.Nothing$.
         * - scala.Null to scala.runtime.Null$.
        ]#
        if sym1 == defn.NothingClass: "scala.runtime.Nothing$"
        elif sym1 == defn.NullClass: "scala.runtime.Null$"
        else: sym1.javaClassName

    private def classBinaryName(sym: Symbol)(using Context): String = s"L{className(sym)};"
