# package dotty.tools.dotc
# package core
from scala.collection import mutable
from scala.annotation import switch
from scala.annotation.internal import sharable
from Names import *
from Symbols import *
from Contexts import *

object StdNames:
    object str:
        """ Base strings from which synthetic names are derived."""
        inline val SETTER_SUFFIX = "_="
        inline val EXPAND_SEPARATOR = "$$"
        inline val TRAIT_SETTER_SEPARATOR = "$_setter_$"
        inline val SUPER_PREFIX = "super$"
        inline val INITIALIZER_PREFIX = "initial$"
        inline val AVOID_CLASH_SUFFIX = "$_avoid_name_clash_$"
        inline val MODULE_SUFFIX = "$"
        inline val TOPLEVEL_SUFFIX = "$package"
        inline val NAME_JOIN = "$"
        inline val DEFAULT_GETTER = "$default$"
        inline val LOCALDUMMY_PREFIX = "<local "  # owner of local blocks
        inline val ANON_CLASS = "$anon"
        inline val ANON_FUN = "$anonfun"
        inline val SPECIALIZED_TRAIT_SUFFIX = "$$sp"
        inline val SPECIALIZED_TRAIT_IMPL_SUFFIX = "$impl"
        inline val SPECIALIZED_TRAIT_TYPE_SEP = "$"
        inline val REPL_SESSION_LINE = "rs$line$"
        inline val REPL_ASSIGN_SUFFIX = "$assign"
        inline val REPL_RES_PREFIX = "res"
        inline val MODULE_INSTANCE_FIELD = "MODULE$"
        inline val Function = "Function"
        inline val ContextFunction = "ContextFunction"
        inline val ErasedContextFunction = "ErasedContextFunction"
        inline val AbstractFunction = "AbstractFunction"
        inline val Tuple = "Tuple"
        inline val Product = "Product"
        @sharable private val disallowed = java.util.regex.Pattern.compile("[<>]")
        def sanitize(str: String): String = disallowed.matcher(str).replaceAll("\\$")

    trait DefinedNames[N <: Name]:
        #[protected]# #[implicit]# def fromString(s: String): N
        #[protected]# def fromName(name: Name): N = fromString(name.toString)
        private val kws = mutable.Set.empty[N]

        #[protected]# def kw(name: N): N =
            kws += name
            name

        val keywords: collection.Set[N] = kws

    trait ScalaNames[N <: Name] extends DefinedNames[N]:
        #[protected]# def encode(s: String): N = fromName(fromString(s).encode)
        # Keywords, need to come first -----------------------

        val ABSTRACTkw: N = kw("abstract")
        val CASEkw: N = kw("case")
        val CLASSkw: N = kw("class")
        val CATCHkw: N = kw("catch")
        val DEFkw: N = kw("def")
        val DOkw: N = kw("do")
        val ELSEkw: N = kw("else")
        val EXTENDSkw: N = kw("extends")
        val FALSEkw: N = kw("false")
        val FINALkw: N = kw("final")
        val FINALLYkw: N = kw("finally")
        val FORkw: N = kw("for")
        val FORSOMEkw: N = kw("forSome")
        val IFkw: N = kw("if")
        val IMPLICITkw: N = kw("implicit")
        val IMPORTkw: N = kw("import")
        val LAZYkw: N = kw("lazy")
        val MACROkw: N = kw("macro")
        val MATCHkw: N = kw("match")
        val NEWkw: N = kw("new")
        val NULLkw: N = kw("null")
        val OBJECTkw: N = kw("object")
        val OVERRIDEkw: N = kw("override")
        val PACKAGEkw: N = kw("package")
        val PRIVATEkw: N = kw("private")
        val PROTECTEDkw: N = kw("protected")
        val RETURNkw: N = kw("return")
        val SEALEDkw: N = kw("sealed")
        val SUPERkw: N = kw("super")
        val THENkw: N = kw("then")
        val THISkw: N = kw("this")
        val THROWkw: N = kw("throw")
        val TRAITkw: N = kw("trait")
        val TRUEkw: N = kw("true")
        val TRYkw: N = kw("try")
        val TYPEkw: N = kw("type")
        val VALkw: N = kw("val")
        val VARkw: N = kw("var")
        val WITHkw: N = kw("with")
        val WHILEkw: N = kw("while")
        val YIELDkw: N = kw("yield")
        val DOTkw: N = kw(".")
        val USCOREkw: N = kw("_")
        val COLONkw: N = kw(":")
        val EQUALSkw: N = kw("=")
        val ARROWkw: N = kw("=>")
        val LARROWkw: N = kw("<-")
        val SUBTYPEkw: N = kw("<:")
        val VIEWBOUNDkw: N = kw("<%")
        val SUPERTYPEkw: N = kw(">:")
        val HASHkw: N = kw("#")
        val ATkw: N = kw("@")
        val ANON_CLASS: N = str.ANON_CLASS
        val ANON_FUN: N = str.ANON_FUN
        val BITMAP_PREFIX: N = "bitmap$"  # @darkdimius: $bitmap? Also, the next 4 names are unused.
        val BITMAP_NORMAL: N = BITMAP_PREFIX  # initialization bitmap for public/protected lazy vals
        val BITMAP_TRANSIENT: N = s"{BITMAP_PREFIX}trans$"  # initialization bitmap for transient lazy vals
        val BITMAP_CHECKINIT: N = s"{BITMAP_PREFIX}init$"  # initialization bitmap for checkinit values
        val BITMAP_CHECKINIT_TRANSIENT: N = s"{BITMAP_PREFIX}inittrans$"  # initialization bitmap for transient checkinit values
        val DEFAULT_GETTER: N = str.DEFAULT_GETTER
        val DEFAULT_GETTER_INIT: N = "$lessinit$greater"
        val DO_WHILE_PREFIX: N = "doWhile$"
        val DOLLAR_VALUES: N = "$values"
        val DOLLAR_NEW: N = "$new"
        val EMPTY: N = ""
        val EMPTY_PACKAGE: N = "<empty>"
        val EXCEPTION_RESULT_PREFIX: N = "exceptionResult"
        val EXPAND_SEPARATOR: N = str.EXPAND_SEPARATOR
        val IMPORT: N = "<import>"
        val MODULE_SUFFIX: N = str.MODULE_SUFFIX
        val OPS_PACKAGE: N = "<special-ops>"
        val OVERLOADED: N = "<overloaded>"
        val PACKAGE: N = "package"
        val PACKAGE_INFO: N = "package-info"
        val ROOT: N = "<root>"
        val SPEC: N = "$spec"
        val SPECIALIZED_SUFFIX: N = "$sp"
        val SUPER_PREFIX: N = "super$"
        val WHILE_PREFIX: N = "while$"
        val DEFAULT_EXCEPTION_NAME: N = "ex$"
        val INITIALIZER_PREFIX: N = "initial$"
        val BOUNDTYPE_ANNOT: N = "$boundType$"
        val QUOTE: N = "'"
        val TYPE_QUOTE: N = "type_'"
        val TRAIT_SETTER_SEPARATOR: N = str.TRAIT_SETTER_SEPARATOR
        val AMBIGUOUS: N = "/* ambiguous */"
        val MISSING: N = "/* missing */"
        # value types (and AnyRef) are all used as terms as well
        # as (at least) arguments to the @specialize annotation.
        val Boolean: N = "Boolean"
        val Byte: N = "Byte"
        val Char: N = "Char"
        val Double: N = "Double"
        val Float: N = "Float"
        val Int: N = "Int"
        val Long: N = "Long"
        val Short: N = "Short"
        val Unit: N = "Unit"

        val ScalaValueNames: _root_.scala.List[N] =
            _root_.scala.List(Byte, Char, Short, Int, Long, Float, Double, Boolean, Unit)

        # some types whose companions we utilize
        val AnyRef: N = "AnyRef"
        val Array: N = "Array"
        val List: N = "List"
        val Seq: N = "Seq"
        val Symbol: N = "Symbol"
        val ClassTag: N = "ClassTag"
        val classTag: N = "classTag"
        val WeakTypeTag: N = "WeakTypeTag"
        val TypeTag: N = "TypeTag"
        val typeTag: N = "typeTag"
        val Expr: N = "Expr"
        val String: N = "String"
        val Option: N = "Option"
        val Annotation: N = "Annotation"
        # fictions we use as both types and terms
        val ERROR: N = "<error>"
        val NO_NAME: N = "<none>"  # formerly NOSYMBOL
        val WILDCARD: N = "_"
        # ----- Type names -----------------------------------------

        val BYNAME_PARAM_CLASS: N = "<byname>"
        val EQUALS_PATTERN: N = "<equals>"
        val LOCAL_CHILD: N = "<local child>"
        val REPEATED_PARAM_CLASS: N = "<repeated>"
        val WILDCARD_STAR: N = "_*"
        val REIFY_TREECREATOR_PREFIX: N = "$treecreator"
        val REIFY_TYPECREATOR_PREFIX: N = "$typecreator"
        val Any: N = "Any"
        val AnyKind: N = "AnyKind"
        val AnyVal: N = "AnyVal"
        val ExprApi: N = "ExprApi"
        val Mirror: N = "Mirror"
        val Nothing: N = "Nothing"
        val NotNull: N = "NotNull"
        val Null: N = "Null"
        val Object: N = "Object"
        val FlexibleType: N = "<FlexibleType>"
        val FromJavaObject: N = "<FromJavaObject>"
        val Record: N = "Record"
        val Product: N = "Product"
        val PartialFunction: N = "PartialFunction"
        val PrefixType: N = "PrefixType"
        val Serializable: N = "Serializable"
        val Singleton: N = "Singleton"
        val Throwable: N = "Throwable"
        val IOOBException: N = "IndexOutOfBoundsException"
        val FunctionXXL: N = "FunctionXXL"
        val Abs: N = "Abs"
        val And: N = "&&"
        val BitwiseAnd: N = "BitwiseAnd"
        val BitwiseOr: N = "BitwiseOr"
        val Div: N = "/"
        val Equals: N = "=="
        val Ge: N = ">="
        val Gt: N = ">"
        val IsConst: N = "IsConst"
        val Le: N = "<="
        val Length: N = "Length"
        val Lt: N = "<"
        val Matches: N = "Matches"
        val Max: N = "Max"
        val Min: N = "Min"
        val Minus: N = "-"
        val Mod: N = "%"
        val Negate: N = "Negate"
        val Not: N = "!"
        val NotEquals: N = "!="
        val NumberOfLeadingZeros: N = "NumberOfLeadingZeros"
        val Or: N = "||"
        val Plus: N = "+"
        val S: N = "S"
        val Substring: N = "Substring"
        val CharAt: N = "CharAt"
        val Times: N = "*"
        val ToInt: N = "ToInt"
        val ToLong: N = "ToLong"
        val ToFloat: N = "ToFloat"
        val ToDouble: N = "ToDouble"
        val ToString: N = "ToString"
        val Xor: N = "^"
        val ClassManifest: N = "ClassManifest"
        val Enum: N = "Enum"
        val Group: N = "Group"
        val Tree: N = "Tree"
        val Type: N = "Type"
        val TypeTree: N = "TypeTree"
        val Underlying: N = "Underlying"
        # Annotation simple names, used in Namer
        val BeanPropertyAnnot: N = "BeanProperty"
        val BooleanBeanPropertyAnnot: N = "BooleanBeanProperty"
        val bridgeAnnot: N = "bridge"
        # Classfile Attributes
        val AnnotationDefaultATTR: N = "AnnotationDefault"
        val BridgeATTR: N = "Bridge"
        val CodeATTR: N = "Code"
        val ConstantValueATTR: N = "ConstantValue"
        val DeprecatedATTR: N = "Deprecated"
        val ExceptionsATTR: N = "Exceptions"
        val InnerClassesATTR: N = "InnerClasses"
        val MethodParametersATTR: N = "MethodParameters"
        val LineNumberTableATTR: N = "LineNumberTable"
        val LocalVariableTableATTR: N = "LocalVariableTable"
        val RecordATTR: N = "Record"
        val RuntimeVisibleAnnotationATTR: N = "RuntimeVisibleAnnotations"  # RetentionPolicy.RUNTIME
        val RuntimeInvisibleAnnotationATTR: N = "RuntimeInvisibleAnnotations"  # RetentionPolicy.CLASS
        val RuntimeParamAnnotationATTR: N = "RuntimeVisibleParameterAnnotations"  # RetentionPolicy.RUNTIME (annotations on parameters)
        val RuntimeVisibleTypeAnnotationATTR: N = "RuntimeVisibleTypeAnnotations"  # RetentionPolicy.RUNTIME (annotations on types)
        val RuntimeInvisibleTypeAnnotationATTR: N = "RuntimeInvisibleTypeAnnotations"  # RetentionPolicy.CLASS (annotations on types)
        val ScalaATTR: N = "Scala"
        val ScalaSignatureATTR: N = "ScalaSig"
        val TASTYATTR: N = "TASTY"
        val SignatureATTR: N = "Signature"
        val SourceFileATTR: N = "SourceFile"
        val SyntheticATTR: N = "Synthetic"
        val PermittedSubclassesATTR: N = "PermittedSubclasses"
        # ----- Term names -----------------------------------------

        # Compiler-internal
        val CBCompanion: N = "<context-bound-companion>"
        val CONSTRUCTOR: N = "<init>"
        val STATIC_CONSTRUCTOR: N = "<clinit>"
        val EVT2U: N = "evt2u$"
        val EQEQ_LOCAL_VAR: N = "eqEqTemp$"
        val LAZY_FIELD_OFFSET: N = "OFFSET$"
        val OOS_EXISTENTIAL: N = "<out-of-scope-existential>"
        val OUTER: N = "$outer"
        val REFINE_CLASS: N = "<refinement>"
        val ROOTPKG: N = "_root_"
        val SELF: N = "$this"
        val SKOLEM: N = "<skolem>"
        val TRAIT_CONSTRUCTOR: N = "$init$"
        val TRY_BLOCK: N = "<try block>"
        val THROWS: N = "$throws"
        val U2EVT: N = "u2evt$"
        val ALLARGS: N = "$allArgs"
        val UPARROW: N = "^"
        val Nil: N = "Nil"
        val Predef: N = "Predef"
        val BoxedUnit: N = "BoxedUnit"
        val x_0: N = "x$0"
        val x_1: N = "x$1"
        val x_2: N = "x$2"
        val x_3: N = "x$3"
        val x_4: N = "x$4"
        val x_5: N = "x$5"
        val x_6: N = "x$6"
        val x_7: N = "x$7"
        val x_8: N = "x$8"
        val x_9: N = "x$9"
        val _1: N = "_1"
        val _2: N = "_2"
        val _3: N = "_3"
        val _4: N = "_4"
        val _5: N = "_5"
        val _6: N = "_6"
        val _7: N = "_7"
        val _8: N = "_8"
        val _9: N = "_9"
        val _10: N = "_10"
        val _11: N = "_11"
        val _12: N = "_12"
        val _13: N = "_13"
        val _14: N = "_14"
        val _15: N = "_15"
        val _16: N = "_16"
        val _17: N = "_17"
        val _18: N = "_18"
        val _19: N = "_19"
        val _20: N = "_20"
        val _21: N = "_21"
        val _22: N = "_22"
        val * : N = "*"
        val ? : N = "?"
        val ??? : N = "???"
        val genericWrapArray: N = "genericWrapArray"
        def wrapRefArray: N = "wrapRefArray"
        def wrapXArray(clsName: Name): N = "wrap" + clsName + "Array"
        # Compiler utilized names

        val AnnotatedType: N = "AnnotatedType"
        val AppliedTypeTree: N = "AppliedTypeTree"
        val ArrayAnnotArg: N = "ArrayAnnotArg"
        val CAP: N = "CAP"
        val CapSet: N = "CapSet"
        val Constant: N = "Constant"
        val ConstantType: N = "ConstantType"
        val Eql: N = "Eql"
        val EnumValue: N = "EnumValue"
        val ExistentialTypeTree: N = "ExistentialTypeTree"
        val Flag: N = "Flag"
        val Fields: N = "Fields"
        val From: N = "From"
        val Ident: N = "Ident"
        val Import: N = "Import"
        val Literal: N = "Literal"
        val LiteralAnnotArg: N = "LiteralAnnotArg"
        val Matchable: N = "Matchable"
        val MatchCase: N = "MatchCase"
        val MirroredElemTypes: N = "MirroredElemTypes"
        val MirroredElemLabels: N = "MirroredElemLabels"
        val MirroredLabel: N = "MirroredLabel"
        val MirroredMonoType: N = "MirroredMonoType"
        val MirroredType: N = "MirroredType"
        val Modifiers: N = "Modifiers"
        val NamedTuple: N = "NamedTuple"
        val NestedAnnotArg: N = "NestedAnnotArg"
        val NoFlags: N = "NoFlags"
        val NoPrefix: N = "NoPrefix"
        val NoSymbol: N = "NoSymbol"
        val NoType: N = "NoType"
        val Pair: N = "Pair"
        val Ref: N = "Ref"
        val RootPackage: N = "RootPackage"
        val RootClass: N = "RootClass"
        val Select: N = "Select"
        val Self: N = "Self"
        val Snippet: N = "Snippet"
        val StringContext: N = "StringContext"
        val This: N = "This"
        val ThisType: N = "ThisType"
        val Tuple2: N = "Tuple2"
        val Tuple: N = "Tuple"
        val TYPE_ : N = "TYPE"
        val TypeApply: N = "TypeApply"
        val TypeRef: N = "TypeRef"
        val UNIT: N = "UNIT"
        val WitnessNames: N = "WitnessNames"
        val acc: N = "acc"
        val adhocExtensions: N = "adhocExtensions"
        val `and`: N = "and"
        val andThen: N = "andThen"
        val annotation: N = "annotation"
        val any: N = "any"
        val any2stringadd: N = "any2stringadd"
        val anyClass: N = "anyClass"
        val anyHash: N = "anyHash"
        val anyValClass: N = "anyValClass"
        val append: N = "append"
        val apply: N = "apply"
        val applyDynamic: N = "applyDynamic"
        val applyDynamicNamed: N = "applyDynamicNamed"
        val applyOrElse: N = "applyOrElse"
        val args: N = "args"
        val argv: N = "argv"
        val argGetter: N = "argGetter"
        val arrayClass: N = "arrayClass"
        val arrayElementClass: N = "arrayElementClass"
        val arrayType: N = "arrayType"
        val arrayValue: N = "arrayValue"
        val array_apply: N = "array_apply"
        val array_clone: N = "array_clone"
        val array_length: N = "array_length"
        val array_update: N = "array_update"
        val arraycopy: N = "arraycopy"
        val arity: N = "arity"
        val `as`: N = "as"
        val asTerm: N = "asTerm"
        val asModule: N = "asModule"
        val asMethod: N = "asMethod"
        val asType: N = "asType"
        val asClass: N = "asClass"
        val asInstanceOf_ : N = "asInstanceOf"
        val asInstanceOfPM: N = "$asInstanceOf$"
        val assert_ : N = "assert"
        val assume_ : N = "assume"
        val box: N = "box"
        val `break`: N = "break"
        val build: N = "build"
        val bundle: N = "bundle"
        val bytes: N = "bytes"
        val canEqual_ : N = "canEqual"
        val canEqualAny: N = "canEqualAny"
        val caps: N = "caps"
        val captureChecking: N = "captureChecking"
        val checkInitialized: N = "checkInitialized"
        val classOf: N = "classOf"
        val classType: N = "classType"
        val clone_ : N = "clone"
        val cmd: N = "cmd"
        val command: N = "command"
        val common: N = "common"
        val compiletime: N = "compiletime"
        val compose: N = "compose"
        val conforms_ : N = "$conforms"
        val consume: N = "consume"
        val contents: N = "contents"
        val `continue`: N = "continue"
        val copy: N = "copy"
        val create: N = "create"
        val currentMirror: N = "currentMirror"
        val curried: N = "curried"
        val deferred: N = "deferred"
        val definitions: N = "definitions"
        val delayedInit: N = "delayedInit"
        val delayedInitArg: N = "delayedInit$body"
        val deprecated: N = "deprecated"
        val derived: N = "derived"
        val derives: N = "derives"
        val doubleHash: N = "doubleHash"
        val dotty: N = "dotty"
        val drop: N = "drop"
        val dropRight: N = "dropRight"
        val dynamics: N = "dynamics"
        val elem: N = "elem"
        val elems: N = "elems"
        val emptyValDef: N = "emptyValDef"
        val end: N = "end"
        val ensureAccessible: N = "ensureAccessible"
        val eq: N = "eq"
        val eqInstance: N = "eqInstance"
        val equalsNumChar: N = "equalsNumChar"
        val equalsNumNum: N = "equalsNumNum"
        val equalsNumObject: N = "equalsNumObject"
        val equals_ : N = "equals"
        val erased: N = "erased"
        val error: N = "error"
        val eval: N = "eval"
        val eqlAny: N = "eqlAny"
        val ex: N = "ex"
        val `except`: N = "except"
        val exclude: N = "exclude"
        val exceptCapability: N = "exceptCapability"
        val `extension`: N = "extension"
        val experimental: N = "experimental"
        val f: N = "f"
        val false_ : N = "false"
        val filter: N = "filter"
        val finalize_ : N = "finalize"
        val find_ : N = "find"
        val flagsFromBits: N = "flagsFromBits"
        val flatMap: N = "flatMap"
        val floatHash: N = "floatHash"
        val foreach: N = "foreach"
        val format: N = "format"
        val fresh: N = "fresh"
        val fromDigits: N = "fromDigits"
        val fromProduct: N = "fromProduct"
        val genericArrayOps: N = "genericArrayOps"
        val genericClass: N = "genericClass"
        val get: N = "get"
        val getClass_ : N = "getClass"
        val getOrElse: N = "getOrElse"
        val hasNext: N = "hasNext"
        val hashCode_ : N = "hashCode"
        val _hashCode_ : N = "_hashCode"
        val hash_ : N = "hash"
        val head: N = "head"
        val help: N = "help"
        val higherKinds: N = "higherKinds"
        val idx: N = "idx"
        val identity: N = "identity"
        val implicitConversions: N = "implicitConversions"
        val implicitly: N = "implicitly"
        val `in`: N = "in"
        val initCause: N = "initCause"
        val initially: N = "initially"
        val inline: N = "inline"
        val infix: N = "infix"
        val info: N = "info"
        val inlinedEquals: N = "inlinedEquals"
        val internal: N = "internal"
        val into: N = "into"
        val `is`: N = "is"
        val is_not: N = "is not"
        val isArray: N = "isArray"
        val isDefinedAt: N = "isDefinedAt"
        val isDefinedAtImpl: N = "$isDefinedAt"
        val isDefined: N = "isDefined"
        val isEmpty: N = "isEmpty"
        val isInstanceOf_ : N = "isInstanceOf"
        val isInstanceOfPM: N = "$isInstanceOf$"
        val isSameLabelAs: N = "isSameLabelAs"
        val java: N = "java"
        val key: N = "key"
        val label: N = "label"
        val lang: N = "lang"
        val language: N = "language"
        val length: N = "length"
        val lengthCompare: N = "lengthCompare"
        val local: N = "local"
        val longHash: N = "longHash"
        val macroThis: N = "_this"
        val macroContext: N = "c"
        val main: N = "main"
        val manifest: N = "manifest"
        val ManifestFactory: N = "ManifestFactory"
        val manifestToTypeTag: N = "manifestToTypeTag"
        val map: N = "map"
        val matchWith: N = "matchWith"
        val materializeClassTag: N = "materializeClassTag"
        val materializeWeakTypeTag: N = "materializeWeakTypeTag"
        val materializeTypeTag: N = "materializeTypeTag"
        val maybeCapability: N = "maybeCapability"
        val mirror: N = "mirror"
        val moduleClass: N = "moduleClass"
        val name: N = "name"
        val nameDollar: N = "$name"
        val ne: N = "ne"
        val newFreeTerm: N = "newFreeTerm"
        val newFreeType: N = "newFreeType"
        val newScopeWith: N = "newScopeWith"
        val next: N = "next"
        val nmeNewTermName: N = "newTermName"
        val nmeNewTypeName: N = "newTypeName"
        val nn: N = "nn"
        val noAutoTupling: N = "noAutoTupling"
        val normalize: N = "normalize"
        val `not`: N = "not"
        val not_in: N = "not in"
        val notifyAll_ : N = "notifyAll"
        val notify_ : N = "notify"
        val null_ : N = "null"
        val ofDim: N = "ofDim"
        val on: N = "on"
        val only: N = "only"
        val onlyCapability: N = "onlyCapability"
        val opaque: N = "opaque"
        val open: N = "open"
        val `or`: N = "or"
        val ordinal: N = "ordinal"
        val ordinalDollar: N = "$ordinal"
        val ordinalDollar_ : N = "_$ordinal"
        val origin: N = "origin"
        val parameters: N = "parameters"
        val parts: N = "parts"
        val postfixOps: N = "postfixOps"
        val prefix: N = "prefix"
        val processEscapes: N = "processEscapes"
        val productArity: N = "productArity"
        val productElement: N = "productElement"
        val productElementName: N = "productElementName"
        val productIterator: N = "productIterator"
        val productPrefix: N = "productPrefix"
        val quotes: N = "quotes"
        val r: N = "r"
        val raw_ : N = "raw"
        val readOnlyCapability: N = "readOnlyCapability"
        val rd: N = "rd"
        val refl: N = "refl"
        val reflect: N = "reflect"
        val reflectiveSelectable: N = "reflectiveSelectable"
        val reify: N = "reify"
        val releaseFence: N = "releaseFence"
        val retains: N = "retains"
        val retainsByName: N = "retainsByName"
        val retainsCap: N = "retainsCap"
        val rootMirror: N = "rootMirror"
        val run: N = "run"
        val runOrElse: N = "runOrElse"
        val runtime: N = "runtime"
        val runtimeChecked: N = "runtimeChecked"
        val runtimeClass: N = "runtimeClass"
        val runtimeMirror: N = "runtimeMirror"
        val s: N = "s"
        val sameElements: N = "sameElements"
        val scala: N = "scala"
        val selectDynamic: N = "selectDynamic"
        val selectOverloadedMethod: N = "selectOverloadedMethod"
        val selectTerm: N = "selectTerm"
        val selectType: N = "selectType"
        val _self_ : N = "self"
        val seqToArray: N = "seqToArray"
        val setAccessible: N = "setAccessible"
        val setAnnotations: N = "setAnnotations"
        val setSymbol: N = "setSymbol"
        val setType: N = "setType"
        val setTypeSignature: N = "setTypeSignature"
        val spread: N = "spread"
        val standardInterpolator: N = "standardInterpolator"
        val staticClass: N = "staticClass"
        val staticModule: N = "staticModule"
        val staticPackage: N = "staticPackage"
        val strictEquality: N = "strictEquality"
        val synchronized_ : N = "synchronized"
        val tag: N = "tag"
        val tail: N = "tail"
        val `then`: N = "then"
        val this_ : N = "this"
        val thisPrefix: N = "thisPrefix"
        val throw_ : N = "throw"
        val throws: N = "throws"
        val toArray: N = "toArray"
        val toList: N = "toList"
        val toTuple: N = "toTuple"
        val toObjectArray: N = "toObjectArray"
        val toSeq: N = "toSeq"
        val toString_ : N = "toString"
        val toTypeConstructor: N = "toTypeConstructor"
        val tpe: N = "tpe"
        val tracked: N = "tracked"
        val transparent: N = "transparent"
        val tree: N = "tree"
        val true_ : N = "true"
        val tupled: N = "tupled"
        val typedProductIterator: N = "typedProductIterator"
        val typeTagToManifest: N = "typeTagToManifest"
        val unapply: N = "unapply"
        val unapplySeq: N = "unapplySeq"
        val unbox: N = "unbox"
        val universe: N = "universe"
        val unsafeNulls: N = "unsafeNulls"
        val update: N = "update"
        val updateDynamic: N = "updateDynamic"
        val `uses`: N = "uses"
        val `using`: N = "using"
        val value: N = "value"
        val valueOf: N = "valueOf"
        val fromOrdinal: N = "fromOrdinal"
        val values: N = "values"
        val view_ : N = "view"
        val varargGetter: N = "varargGetter"
        val wait_ : N = "wait"
        val wildcardType: N = "wildcardType"
        val withFilter: N = "withFilter"
        val withFilterIfRefutable: N = "withFilterIfRefutable$"
        val withNames: N = "withNames"
        val witness: N = "witness"
        val WorksheetWrapper: N = "WorksheetWrapper"
        val wrap: N = "wrap"
        val writeReplace: N = "writeReplace"
        val readResolve: N = "readResolve"
        val zero: N = "zero"
        val zip: N = "zip"
        val `++`: N = "++"
        val nothingRuntimeClass: N = "scala.runtime.Nothing$"
        val nullRuntimeClass: N = "scala.runtime.Null$"
        val synthSwitch: N = "$synthSwitch"
        val _scope: N = "$scope"
        val nothingClass: N = "Nothing$"
        val nullClass: N = "Null$"

        val falseModuleClassNames: Set[N] =
            Set(nothingClass, nullClass, nothingRuntimeClass, nullRuntimeClass)

        # unencoded operators
        object raw:
            val AMP: N = "&"
            val BANG: N = "!"
            val BAR: N = "|"
            val DOLLAR: N = "$"
            val GE: N = ">="
            val LAMBDA: N = "λ"
            val LE: N = "<="
            val MINUS: N = "-"
            val NE: N = "!="
            val PLUS: N = "+"
            val SLASH: N = "/"
            val STAR: N = "*"
            val TILDE: N = "~"
            # kind-projector compat symbols
            val MINUS_STAR: N = "-*"
            val PLUS_STAR: N = "+*"
            val MINUS_USCORE: N = "-_"
            val PLUS_USCORE: N = "+_"
            val isUnary: Set[Name | Null] = Set(MINUS, PLUS, TILDE, BANG)

        object specializedTypeNames:
            val Boolean: N = "Z"
            val Byte: N = "B"
            val Char: N = "C"
            val Short: N = "S"
            val Int: N = "I"
            val Long: N = "J"
            val Float: N = "F"
            val Double: N = "D"
            val Void: N = "V"
            val Object: N = "L"
            val prefix: N = "$m"
            val separator: N = "c"
            val suffix: N = "$sp"

        # value-conversion methods
        val toByte: N = "toByte"
        val toShort: N = "toShort"
        val toChar: N = "toChar"
        val toInt: N = "toInt"
        val toLong: N = "toLong"
        val toFloat: N = "toFloat"
        val toDouble: N = "toDouble"
        # primitive operation methods for structural types mostly
        # overlap with the above, but not for these two.
        val toCharacter: N = "toCharacter"
        val toInteger: N = "toInteger"
        # ASCII names for operators
        val ADD: N = "+"
        val AND: N = "&"
        val ASR: N = ">>"
        val DIV: N = "/"
        val EQ: N = "=="
        val EQL: N = "="
        val GE: N = ">="
        val GT: N = ">"
        val HASHHASH: N = "##"
        val LE: N = "<="
        val LSL: N = "<<"
        val LSR: N = ">>>"
        val LT: N = "<"
        val MINUS: N = "-"
        val MOD: N = "%"
        val MUL: N = "*"
        val NE: N = "!="
        val OR: N = "|"
        val PLUS: N = ADD  # technically redundant, but ADD looks funny with MINUS
        val SUB: N = MINUS  # ... as does SUB with PLUS
        val XOR: N = "^"
        val ZAND: N = "&&"
        val ZOR: N = "||"
        val PUREARROW: N = "->"
        val PURECTXARROW: N = "?->"
        # unary operators
        val UNARY_PREFIX: N = "unary_"
        val UNARY_~ : N = "unary_~"
        val UNARY_+ : N = "unary_+"
        val UNARY_- : N = "unary_-"
        val UNARY_! : N = "unary_!"
        # Grouped here so Cleanup knows what tests to perform.
        val CommonOpNames: Set[Name] = Set(OR, XOR, AND, EQ, NE)
        val ConversionNames: Set[Name] = Set(toByte, toChar, toDouble, toFloat, toInt, toLong, toShort)
        val BooleanOpNames: Set[Name] = Set(ZOR, ZAND, UNARY_!) ++ CommonOpNames

        val NumberOpNames: Set[Name] =
            (Set(ADD, SUB, MUL, DIV, MOD, LSL, LSR, ASR, LT, LE, GE, GT) ++ Set(UNARY_+, UNARY_-, UNARY_!) ++ ConversionNames ++ CommonOpNames)

        val add: N = "add"
        val complement: N = "complement"
        val divide: N = "divide"
        val multiply: N = "multiply"
        val negate: N = "negate"
        val positive: N = "positive"
        val shiftLogicalRight: N = "shiftLogicalRight"
        val shiftSignedLeft: N = "shiftSignedLeft"
        val shiftSignedRight: N = "shiftSignedRight"
        val subtract: N = "subtract"
        val takeAnd: N = "takeAnd"
        val takeConditionalAnd: N = "takeConditionalAnd"
        val takeConditionalOr: N = "takeConditionalOr"
        val takeModulo: N = "takeModulo"
        val takeNot: N = "takeNot"
        val takeOr: N = "takeOr"
        val takeRight: N = "takeRight"
        val takeXor: N = "takeXor"
        val testEqual: N = "testEqual"
        val testGreaterOrEqualThan: N = "testGreaterOrEqualThan"
        val testGreaterThan: N = "testGreaterThan"
        val testLessOrEqualThan: N = "testLessOrEqualThan"
        val testLessThan: N = "testLessThan"
        val testNotEqual: N = "testNotEqual"
        val isBoxedNumberOrBoolean: N = "isBoxedNumberOrBoolean"
        val isBoxedNumber: N = "isBoxedNumber"

    class ScalaTermNames extends ScalaNames[TermName]:
        #[protected]# #[implicit]# def fromString(s: String): TermName = termName(s)

        def syntheticParamName(i: Int): TermName =
            match (i: @switch):
            case 0: x_0
            case 1: x_1
            case 2: x_2
            case 3: x_3
            case 4: x_4
            case 5: x_5
            case 6: x_6
            case 7: x_7
            case 8: x_8
            case 9: x_9
            case _: termName("x$" + i)

        def productAccessorName(j: Int): TermName =
            match (j: @switch):
            case 1: nme._1
            case 2: nme._2
            case 3: nme._3
            case 4: nme._4
            case 5: nme._5
            case 6: nme._6
            case 7: nme._7
            case 8: nme._8
            case 9: nme._9
            case 10: nme._10
            case 11: nme._11
            case 12: nme._12
            case 13: nme._13
            case 14: nme._14
            case 15: nme._15
            case 16: nme._16
            case 17: nme._17
            case 18: nme._18
            case 19: nme._19
            case 20: nme._20
            case 21: nme._21
            case 22: nme._22
            case _: termName("_" + j)

        def localDummyName(clazz: Symbol)(using Context): TermName =
            termName(str.LOCALDUMMY_PREFIX + clazz.name + ">")

        def newBitmapName(bitmapPrefix: TermName, n: Int): TermName = bitmapPrefix ++ n.toString
        def selectorName(n: Int): TermName = productAccessorName(n + 1)

        object primitive:
            val arrayApply: TermName = "[]apply"
            val arrayUpdate: TermName = "[]update"
            val arrayLength: TermName = "[]length"
            val names: Set[Name] = Set(arrayApply, arrayUpdate, arrayLength)

        def isPrimitiveName(name: Name): Boolean = primitive.names.contains(name)

    class ScalaTypeNames extends ScalaNames[TypeName]:
        #[protected]# #[implicit]# def fromString(s: String): TypeName = typeName(s)
        def syntheticTypeParamName(i: Int): TypeName = "X" + i
        val Conforms: TypeName = encode("<:<")
        val Uninstantiated: TypeName = "?$"
        val JFunctionPrefix: Seq[TypeName] = (0 `to` 2).map(i => s"scala.runtime.java8.JFunction{i}")
        val JProcedure: Seq[TypeName] = (0 `to` 22).map(i => s"scala.runtime.function.JProcedure{i}")

    trait JavaNames[N <: Name] extends DefinedNames[N]:
        val ABSTRACTkw: N = kw("abstract")
        val ASSERTkw: N = kw("assert")
        val BOOLEANkw: N = kw("boolean")
        val BREAKkw: N = kw("break")
        val BYTEkw: N = kw("byte")
        val CASEkw: N = kw("case")
        val CATCHkw: N = kw("catch")
        val CHARkw: N = kw("char")
        val CLASSkw: N = kw("class")
        val CONSTkw: N = kw("const")
        val CONTINUEkw: N = kw("continue")
        val DEFAULTkw: N = kw("default")
        val DOkw: N = kw("do")
        val DOUBLEkw: N = kw("double")
        val ELSEkw: N = kw("else")
        val ENUMkw: N = kw("enum")
        val EXTENDSkw: N = kw("extends")
        val FALSEkw: N = kw("false")
        val FINALkw: N = kw("final")
        val FINALLYkw: N = kw("finally")
        val FLOATkw: N = kw("float")
        val FORkw: N = kw("for")
        val IFkw: N = kw("if")
        val GOTOkw: N = kw("goto")
        val IMPLEMENTSkw: N = kw("implements")
        val IMPORTkw: N = kw("import")
        val INSTANCEOFkw: N = kw("instanceof")
        val INTkw: N = kw("int")
        val INTERFACEkw: N = kw("interface")
        val LONGkw: N = kw("long")
        val NATIVEkw: N = kw("native")
        val NEWkw: N = kw("new")
        val PACKAGEkw: N = kw("package")
        val PRIVATEkw: N = kw("private")
        val PROTECTEDkw: N = kw("protected")
        val PUBLICkw: N = kw("public")
        val RETURNkw: N = kw("return")
        val SHORTkw: N = kw("short")
        val STATICkw: N = kw("static")
        val STRICTFPkw: N = kw("strictfp")
        val SUPERkw: N = kw("super")
        val SWITCHkw: N = kw("switch")
        val SYNCHRONIZEDkw: N = kw("synchronized")
        val THISkw: N = kw("this")
        val THROWkw: N = kw("throw")
        val THROWSkw: N = kw("throws")
        val TRANSIENTkw: N = kw("transient")
        val TRUEkw: N = kw("true")
        val TRYkw: N = kw("try")
        val VOIDkw: N = kw("void")
        val VOLATILEkw: N = kw("volatile")
        val WHILEkw: N = kw("while")
        val RECORDid: N = "record"
        val VARid: N = "var"
        val YIELDid: N = "yield"
        val BoxedBoolean: N = "java.lang.Boolean"
        val BoxedByte: N = "java.lang.Byte"
        val BoxedCharacter: N = "java.lang.Character"
        val BoxedDouble: N = "java.lang.Double"
        val BoxedFloat: N = "java.lang.Float"
        val BoxedInteger: N = "java.lang.Integer"
        val BoxedLong: N = "java.lang.Long"
        val BoxedNumber: N = "java.lang.Number"
        val BoxedShort: N = "java.lang.Short"
        val Class: N = "java.lang.Class"
        val IOOBException: N = "java.lang.IndexOutOfBoundsException"
        val InvTargetException: N = "java.lang.reflect.InvocationTargetException"
        val MethodAsObject: N = "java.lang.reflect.Method"
        val NPException: N = "java.lang.NullPointerException"
        val Object: N = "java.lang.Object"
        val String: N = "java.lang.String"
        val Throwable: N = "java.lang.Throwable"
        val ForName: N = "forName"
        val GetCause: N = "getCause"
        val GetClass: N = "getClass"
        val GetClassLoader: N = "getClassLoader"
        val GetComponentType: N = "getComponentType"
        val GetMethod: N = "getMethod"
        val Invoke: N = "invoke"
        val JavaLang: N = "java.lang"
        val BeanProperty: N = "scala.beans.BeanProperty"
        val BooleanBeanProperty: N = "scala.beans.BooleanBeanProperty"
        val JavaSerializable: N = "java.io.Serializable"

    class JavaTermNames extends JavaNames[TermName]:
        #[protected]# def fromString(s: String): TermName = termName(s)

    class JavaTypeNames extends JavaNames[TypeName]:
        #[protected]# def fromString(s: String): TypeName = typeName(s)

    val nme: ScalaTermNames = new ScalaTermNames
    val tpnme: ScalaTypeNames = new ScalaTypeNames
    val jnme: JavaTermNames = new JavaTermNames
    val jtpnme: JavaTypeNames = new JavaTypeNames
