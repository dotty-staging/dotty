# package dotty.tools.dotc
# package core
from scala.collection import mutable
from scala.annotation import switch
from scala.annotation.internal import sharable
from .Names import *
from .Symbols import *
from .Contexts import *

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

    abstract class DefinedNames[N <: Name]:
        extension (s: String) def N: N
        #[protected]# open def fromName(name: Name): N = name.toString.N
        private val kws = mutable.Set.empty[N]

        #[protected]# open def kw(name: N): N =
            kws += name
            name

        val keywords: collection.Set[N] = kws

    abstract class ScalaNames[N <: Name] extends DefinedNames[N]:
        #[protected]# open def encode(s: String): N = fromName(s.N.encode)
        # Keywords, need to come first -----------------------

        val ABSTRACTkw = kw("abstract".N)
        val CASEkw = kw("case".N)
        val CLASSkw = kw("class".N)
        val CATCHkw = kw("catch".N)
        val DEFkw = kw("def".N)
        val DOkw = kw("do".N)
        val ELSEkw = kw("else".N)
        val EXTENDSkw = kw("extends".N)
        val FALSEkw = kw("false".N)
        val FINALkw = kw("final".N)
        val FINALLYkw = kw("finally".N)
        val FORkw = kw("for".N)
        val FORSOMEkw = kw("forSome".N)
        val IFkw = kw("if".N)
        val IMPLICITkw = kw("implicit".N)
        val IMPORTkw = kw("import".N)
        val LAZYkw = kw("lazy".N)
        val MACROkw = kw("macro".N)
        val MATCHkw = kw("match".N)
        val NEWkw = kw("new".N)
        val NULLkw = kw("null".N)
        val OBJECTkw = kw("object".N)
        val OVERRIDEkw = kw("override".N)
        val PACKAGEkw = kw("package".N)
        val PRIVATEkw = kw("private".N)
        val PROTECTEDkw = kw("protected".N)
        val RETURNkw = kw("return".N)
        val SEALEDkw = kw("sealed".N)
        val SUPERkw = kw("super".N)
        val THENkw = kw("then".N)
        val THISkw = kw("this".N)
        val THROWkw = kw("throw".N)
        val TRAITkw = kw("trait".N)
        val TRUEkw = kw("true".N)
        val TRYkw = kw("try".N)
        val TYPEkw = kw("type".N)
        val VALkw = kw("val".N)
        val VARkw = kw("var".N)
        val WITHkw = kw("with".N)
        val WHILEkw = kw("while".N)
        val YIELDkw = kw("yield".N)
        val DOTkw = kw(".".N)
        val USCOREkw = kw("_".N)
        val COLONkw = kw(":".N)
        val EQUALSkw = kw("=".N)
        val ARROWkw = kw("=>".N)
        val LARROWkw = kw("<-".N)
        val SUBTYPEkw = kw("<:".N)
        val VIEWBOUNDkw = kw("<%".N)
        val SUPERTYPEkw = kw(">:".N)
        val HASHkw = kw("#".N)
        val ATkw = kw("@".N)
        open val ANON_CLASS = str.ANON_CLASS.N
        open val ANON_FUN = str.ANON_FUN.N
        open val BITMAP_PREFIX = "bitmap$".N  # @darkdimius: $bitmap? Also, the next 4 names are unused.
        open val BITMAP_NORMAL = BITMAP_PREFIX  # initialization bitmap for public/protected lazy vals
        open val BITMAP_TRANSIENT = s"{BITMAP_PREFIX}trans$".N  # initialization bitmap for transient lazy vals
        open val BITMAP_CHECKINIT = s"{BITMAP_PREFIX}init$".N  # initialization bitmap for checkinit values
        open val BITMAP_CHECKINIT_TRANSIENT = s"{BITMAP_PREFIX}inittrans$".N  # initialization bitmap for transient checkinit values
        open val DEFAULT_GETTER = str.DEFAULT_GETTER.N
        open val DEFAULT_GETTER_INIT = "$lessinit$greater".N
        open val DO_WHILE_PREFIX = "doWhile$".N
        open val DOLLAR_VALUES = "$values".N
        open val DOLLAR_NEW = "$new".N
        open val EMPTY = "".N
        open val EMPTY_PACKAGE = "<empty>".N
        open val EXCEPTION_RESULT_PREFIX = "exceptionResult".N
        open val EXPAND_SEPARATOR = str.EXPAND_SEPARATOR.N
        open val IMPORT = "<import>".N
        open val MODULE_SUFFIX = str.MODULE_SUFFIX.N
        open val OPS_PACKAGE = "<special-ops>".N
        open val OVERLOADED = "<overloaded>".N
        open val PACKAGE = "package".N
        open val PACKAGE_INFO = "package-info".N
        open val ROOT = "<root>".N
        open val SPEC = "$spec".N
        open val SPECIALIZED_SUFFIX = "$sp".N
        open val SUPER_PREFIX = "super$".N
        open val WHILE_PREFIX = "while$".N
        open val DEFAULT_EXCEPTION_NAME = "ex$".N
        open val INITIALIZER_PREFIX = "initial$".N
        open val BOUNDTYPE_ANNOT = "$boundType$".N
        open val QUOTE = "'".N
        open val TYPE_QUOTE = "type_'".N
        open val TRAIT_SETTER_SEPARATOR = str.TRAIT_SETTER_SEPARATOR.N
        open val AMBIGUOUS = "/* ambiguous */".N
        open val MISSING = "/* missing */".N
        # value types (and AnyRef) are all used as terms as well
        # as (at least) arguments to the @specialize annotation.
        inline val Boolean = "Boolean".N
        inline val Byte = "Byte".N
        inline val Char = "Char".N
        inline val Double = "Double".N
        inline val Float = "Float".N
        inline val Int = "Int".N
        inline val Long = "Long".N
        inline val Short = "Short".N
        inline val Unit = "Unit".N

        val ScalaValueNames: _root_.scala.List[N] =
            _root_.scala.List(Byte, Char, Short, Int, Long, Float, Double, Boolean, Unit)

        # some types whose companions we utilize
        inline val AnyRef = "AnyRef".N
        inline val Array = "Array".N
        inline val List = "List".N
        inline val Seq = "Seq".N
        inline val Symbol = "Symbol".N
        inline val ClassTag = "ClassTag".N
        inline val classTag = "classTag".N
        inline val WeakTypeTag = "WeakTypeTag".N
        inline val TypeTag = "TypeTag".N
        inline val typeTag = "typeTag".N
        inline val Expr = "Expr".N
        inline val String = "String".N
        inline val Option = "Option".N
        inline val Annotation = "Annotation".N
        # fictions we use as both types and terms
        inline val ERROR = "<error>".N
        inline val NO_NAME = "<none>".N  # formerly NOSYMBOL
        inline val WILDCARD = "_".N
        # ----- Type names -----------------------------------------

        inline val BYNAME_PARAM_CLASS = "<byname>".N
        inline val EQUALS_PATTERN = "<equals>".N
        inline val LOCAL_CHILD = "<local child>".N
        inline val REPEATED_PARAM_CLASS = "<repeated>".N
        inline val WILDCARD_STAR = "_*".N
        inline val REIFY_TREECREATOR_PREFIX = "$treecreator".N
        inline val REIFY_TYPECREATOR_PREFIX = "$typecreator".N
        inline val Any = "Any".N
        inline val AnyKind = "AnyKind".N
        inline val AnyVal = "AnyVal".N
        inline val ExprApi = "ExprApi".N
        inline val Mirror = "Mirror".N
        inline val Nothing = "Nothing".N
        inline val NotNull = "NotNull".N
        inline val Null = "Null".N
        inline val Object = "Object".N
        inline val FlexibleType = "<FlexibleType>".N
        inline val FromJavaObject = "<FromJavaObject>".N
        inline val Record = "Record".N
        inline val Product = "Product".N
        inline val PartialFunction = "PartialFunction".N
        inline val PrefixType = "PrefixType".N
        inline val Serializable = "Serializable".N
        inline val Singleton = "Singleton".N
        inline val Throwable = "Throwable".N
        inline val IOOBException = "IndexOutOfBoundsException".N
        inline val FunctionXXL = "FunctionXXL".N
        inline val Abs = "Abs".N
        inline val And = "&&".N
        inline val BitwiseAnd = "BitwiseAnd".N
        inline val BitwiseOr = "BitwiseOr".N
        inline val Div = "/".N
        inline val Equals = "==".N
        inline val Ge = ">=".N
        inline val Gt = ">".N
        inline val IsConst = "IsConst".N
        inline val Le = "<=".N
        inline val Length = "Length".N
        inline val Lt = "<".N
        inline val Matches = "Matches".N
        inline val Max = "Max".N
        inline val Min = "Min".N
        inline val Minus = "-".N
        inline val Mod = "%".N
        inline val Negate = "Negate".N
        inline val Not = "!".N
        inline val NotEquals = "!=".N
        inline val NumberOfLeadingZeros = "NumberOfLeadingZeros".N
        inline val Or = "||".N
        inline val Plus = "+".N
        inline val S = "S".N
        inline val Substring = "Substring".N
        inline val CharAt = "CharAt".N
        inline val Times = "*".N
        inline val ToInt = "ToInt".N
        inline val ToLong = "ToLong".N
        inline val ToFloat = "ToFloat".N
        inline val ToDouble = "ToDouble".N
        inline val ToString = "ToString".N
        inline val Xor = "^".N
        inline val ClassManifest = "ClassManifest".N
        inline val Enum = "Enum".N
        inline val Group = "Group".N
        inline val Tree = "Tree".N
        inline val Type = "Type".N
        inline val TypeTree = "TypeTree".N
        inline val Underlying = "Underlying".N
        # Annotation simple names, used in Namer
        inline val BeanPropertyAnnot = "BeanProperty".N
        inline val BooleanBeanPropertyAnnot = "BooleanBeanProperty".N
        inline val bridgeAnnot = "bridge".N
        # Classfile Attributes
        inline val AnnotationDefaultATTR = "AnnotationDefault".N
        inline val BridgeATTR = "Bridge".N
        inline val CodeATTR = "Code".N
        inline val ConstantValueATTR = "ConstantValue".N
        inline val DeprecatedATTR = "Deprecated".N
        inline val ExceptionsATTR = "Exceptions".N
        inline val InnerClassesATTR = "InnerClasses".N
        inline val MethodParametersATTR = "MethodParameters".N
        inline val LineNumberTableATTR = "LineNumberTable".N
        inline val LocalVariableTableATTR = "LocalVariableTable".N
        inline val RecordATTR = "Record".N
        inline val RuntimeVisibleAnnotationATTR = "RuntimeVisibleAnnotations".N  # RetentionPolicy.RUNTIME.N
        inline val RuntimeInvisibleAnnotationATTR = "RuntimeInvisibleAnnotations".N  # RetentionPolicy.CLASS.N
        inline val RuntimeParamAnnotationATTR = "RuntimeVisibleParameterAnnotations".N  # RetentionPolicy.RUNTIME (annotations on parameters).N
        inline val RuntimeVisibleTypeAnnotationATTR = "RuntimeVisibleTypeAnnotations".N  # RetentionPolicy.RUNTIME (annotations on types).N
        inline val RuntimeInvisibleTypeAnnotationATTR = "RuntimeInvisibleTypeAnnotations".N  # RetentionPolicy.CLASS (annotations on types).N
        inline val ScalaATTR = "Scala".N
        inline val ScalaSignatureATTR = "ScalaSig".N
        inline val TASTYATTR = "TASTY".N
        inline val SignatureATTR = "Signature".N
        inline val SourceFileATTR = "SourceFile".N
        inline val SyntheticATTR = "Synthetic".N
        inline val PermittedSubclassesATTR = "PermittedSubclasses".N
        # ----- Term names -----------------------------------------

        # Compiler-internal
        open val CBCompanion = "<context-bound-companion>".N
        open val CONSTRUCTOR = "<init>".N
        open val STATIC_CONSTRUCTOR = "<clinit>".N
        open val EVT2U = "evt2u$".N
        open val EQEQ_LOCAL_VAR = "eqEqTemp$".N
        open val LAZY_FIELD_OFFSET = "OFFSET$".N
        open val OOS_EXISTENTIAL = "<out-of-scope-existential>".N
        open val OUTER = "$outer".N
        open val REFINE_CLASS = "<refinement>".N
        open val ROOTPKG = "_root_".N
        open val SELF = "$this".N
        open val SKOLEM = "<skolem>".N
        open val TRAIT_CONSTRUCTOR = "$init$".N
        open val TRY_BLOCK = "<try block>".N
        open val THROWS = "$throws".N
        open val U2EVT = "u2evt$".N
        open val ALLARGS = "$allArgs".N
        open val UPARROW = "^".N
        inline val Nil = "Nil".N
        inline val Predef = "Predef".N
        inline val BoxedUnit = "BoxedUnit".N
        open val x_0 = "x$0".N
        open val x_1 = "x$1".N
        open val x_2 = "x$2".N
        open val x_3 = "x$3".N
        open val x_4 = "x$4".N
        open val x_5 = "x$5".N
        open val x_6 = "x$6".N
        open val x_7 = "x$7".N
        open val x_8 = "x$8".N
        open val x_9 = "x$9".N
        open val _1 = "_1".N
        open val _2 = "_2".N
        open val _3 = "_3".N
        open val _4 = "_4".N
        open val _5 = "_5".N
        open val _6 = "_6".N
        open val _7 = "_7".N
        open val _8 = "_8".N
        open val _9 = "_9".N
        open val _10 = "_10".N
        open val _11 = "_11".N
        open val _12 = "_12".N
        open val _13 = "_13".N
        open val _14 = "_14".N
        open val _15 = "_15".N
        open val _16 = "_16".N
        open val _17 = "_17".N
        open val _18 = "_18".N
        open val _19 = "_19".N
        open val _20 = "_20".N
        open val _21 = "_21".N
        open val _22 = "_22".N
        open val * = "*".N
        open val ? = "?".N
        open val ??? = "???".N
        open val genericWrapArray = "genericWrapArray".N
        open def wrapRefArray = "wrapRefArray".N
        open def wrapXArray(clsName: Name) = ("wrap" + clsName + "Array").N
        # Compiler utilized names

        open val AnnotatedType = "AnnotatedType".N
        open val AppliedTypeTree = "AppliedTypeTree".N
        open val ArrayAnnotArg = "ArrayAnnotArg".N
        open val CAP = "CAP".N
        open val CapSet = "CapSet".N
        open val Constant = "Constant".N
        open val ConstantType = "ConstantType".N
        open val Eql = "Eql".N
        open val EnumValue = "EnumValue".N
        open val ExistentialTypeTree = "ExistentialTypeTree".N
        open val Flag = "Flag".N
        open val Fields = "Fields".N
        open val From = "From".N
        open val Ident = "Ident".N
        open val Import = "Import".N
        open val Literal = "Literal".N
        open val LiteralAnnotArg = "LiteralAnnotArg".N
        open val Matchable = "Matchable".N
        open val MatchCase = "MatchCase".N
        open val MirroredElemTypes = "MirroredElemTypes".N
        open val MirroredElemLabels = "MirroredElemLabels".N
        open val MirroredLabel = "MirroredLabel".N
        open val MirroredMonoType = "MirroredMonoType".N
        open val MirroredType = "MirroredType".N
        open val Modifiers = "Modifiers".N
        open val NamedTuple = "NamedTuple".N
        open val NestedAnnotArg = "NestedAnnotArg".N
        open val NoFlags = "NoFlags".N
        open val NoPrefix = "NoPrefix".N
        open val NoSymbol = "NoSymbol".N
        open val NoType = "NoType".N
        open val Pair = "Pair".N
        open val Ref = "Ref".N
        open val RootPackage = "RootPackage".N
        open val RootClass = "RootClass".N
        open val Select = "Select".N
        open val Self = "Self".N
        open val Snippet = "Snippet".N
        open val StringContext = "StringContext".N
        open val This = "This".N
        open val ThisType = "ThisType".N
        open val Tuple2 = "Tuple2".N
        open val Tuple = "Tuple".N
        open val TYPE_ = "TYPE".N
        open val TypeApply = "TypeApply".N
        open val TypeRef = "TypeRef".N
        open val UNIT = "UNIT".N
        open val WitnessNames = "WitnessNames".N
        open val acc = "acc".N
        open val adhocExtensions = "adhocExtensions".N
        open val `and` = "and".N
        open val andThen = "andThen".N
        open val annotation = "annotation".N
        open val any = "any".N
        open val any2stringadd = "any2stringadd".N
        open val anyClass = "anyClass".N
        open val anyHash = "anyHash".N
        open val anyValClass = "anyValClass".N
        open val append = "append".N
        open val apply = "apply".N
        open val applyDynamic = "applyDynamic".N
        open val applyDynamicNamed = "applyDynamicNamed".N
        open val applyOrElse = "applyOrElse".N
        open val args = "args".N
        open val argv = "argv".N
        open val argGetter = "argGetter".N
        open val arrayClass = "arrayClass".N
        open val arrayElementClass = "arrayElementClass".N
        open val arrayType = "arrayType".N
        open val arrayValue = "arrayValue".N
        open val array_apply = "array_apply".N
        open val array_clone = "array_clone".N
        open val array_length = "array_length".N
        open val array_update = "array_update".N
        open val arraycopy = "arraycopy".N
        open val arity = "arity".N
        open val `as` = "as".N
        open val asTerm = "asTerm".N
        open val asModule = "asModule".N
        open val asMethod = "asMethod".N
        open val asType = "asType".N
        open val asClass = "asClass".N
        open val asInstanceOf_ = "asInstanceOf".N
        open val asInstanceOfPM = "$asInstanceOf$".N
        open val assert_ = "assert".N
        open val assume_ = "assume".N
        open val box = "box".N
        open val `break` = "break".N
        open val build = "build".N
        open val bundle = "bundle".N
        open val bytes = "bytes".N
        open val canEqual_ = "canEqual".N
        open val canEqualAny = "canEqualAny".N
        open val caps = "caps".N
        open val captureChecking = "captureChecking".N
        open val checkInitialized = "checkInitialized".N
        open val classOf = "classOf".N
        open val classType = "classType".N
        open val clone_ = "clone".N
        open val cmd = "cmd".N
        open val command = "command".N
        open val common = "common".N
        open val compiletime = "compiletime".N
        open val compose = "compose".N
        open val conforms_ = "$conforms".N
        open val consume = "consume".N
        open val contents = "contents".N
        open val `continue` = "continue".N
        open val copy = "copy".N
        open val create = "create".N
        open val currentMirror = "currentMirror".N
        open val curried = "curried".N
        open val deferred = "deferred".N
        open val definitions = "definitions".N
        open val delayedInit = "delayedInit".N
        open val delayedInitArg = "delayedInit$body".N
        open val deprecated = "deprecated".N
        open val derived = "derived".N
        open val derives = "derives".N
        open val doubleHash = "doubleHash".N
        open val dotty = "dotty".N
        open val drop = "drop".N
        open val dropRight = "dropRight".N
        open val dynamics = "dynamics".N
        open val elem = "elem".N
        open val elems = "elems".N
        open val emptyValDef = "emptyValDef".N
        open val end = "end".N
        open val ensureAccessible = "ensureAccessible".N
        open val eq = "eq".N
        open val eqInstance = "eqInstance".N
        open val equalsNumChar = "equalsNumChar".N
        open val equalsNumNum = "equalsNumNum".N
        open val equalsNumObject = "equalsNumObject".N
        open val equals_ = "equals".N
        open val erased = "erased".N
        open val error = "error".N
        open val eval = "eval".N
        open val eqlAny = "eqlAny".N
        open val ex = "ex".N
        open val `except` = "except".N
        open val exclude = "exclude".N
        open val exceptCapability = "exceptCapability".N
        open val `extension` = "extension".N
        open val experimental = "experimental".N
        open val f = "f".N
        open val false_ = "false".N
        open val filter = "filter".N
        open val finalize_ = "finalize".N
        open val find_ = "find".N
        open val flagsFromBits = "flagsFromBits".N
        open val flatMap = "flatMap".N
        open val floatHash = "floatHash".N
        open val foreach = "foreach".N
        open val format = "format".N
        open val fresh = "fresh".N
        open val fromDigits = "fromDigits".N
        open val fromProduct = "fromProduct".N
        open val genericArrayOps = "genericArrayOps".N
        open val genericClass = "genericClass".N
        open val get = "get".N
        open val getClass_ = "getClass".N
        open val getOrElse = "getOrElse".N
        open val hasNext = "hasNext".N
        open val hashCode_ = "hashCode".N
        open val _hashCode_ = "_hashCode".N
        open val hash_ = "hash".N
        open val head = "head".N
        open val help = "help".N
        open val higherKinds = "higherKinds".N
        open val idx = "idx".N
        open val identity = "identity".N
        open val implicitConversions = "implicitConversions".N
        open val implicitly = "implicitly".N
        open val `in` = "in".N
        open val initCause = "initCause".N
        open val initially = "initially".N
        open val inline = "inline".N
        open val infix = "infix".N
        open val info = "info".N
        open val inlinedEquals = "inlinedEquals".N
        open val internal = "internal".N
        open val into = "into".N
        open val `is` = "is".N
        open val is_not = "is not".N
        open val isArray = "isArray".N
        open val isDefinedAt = "isDefinedAt".N
        open val isDefinedAtImpl = "$isDefinedAt".N
        open val isDefined = "isDefined".N
        open val isEmpty = "isEmpty".N
        open val isInstanceOf_ = "isInstanceOf".N
        open val isInstanceOfPM = "$isInstanceOf$".N
        open val isSameLabelAs = "isSameLabelAs".N
        open val java = "java".N
        open val key = "key".N
        open val label = "label".N
        open val lang = "lang".N
        open val language = "language".N
        open val length = "length".N
        open val lengthCompare = "lengthCompare".N
        open val local = "local".N
        open val longHash = "longHash".N
        open val macroThis = "_this".N
        open val magic = "magic".N
        open val macroContext = "c".N
        open val main = "main".N
        open val manifest = "manifest".N
        open val ManifestFactory = "ManifestFactory".N
        open val manifestToTypeTag = "manifestToTypeTag".N
        open val map = "map".N
        open val matchWith = "matchWith".N
        open val materializeClassTag = "materializeClassTag".N
        open val materializeWeakTypeTag = "materializeWeakTypeTag".N
        open val materializeTypeTag = "materializeTypeTag".N
        open val maybeCapability = "maybeCapability".N
        open val mirror = "mirror".N
        open val moduleClass = "moduleClass".N
        open val name = "name".N
        open val nameDollar = "$name".N
        open val ne = "ne".N
        open val newFreeTerm = "newFreeTerm".N
        open val newFreeType = "newFreeType".N
        open val newScopeWith = "newScopeWith".N
        open val next = "next".N
        open val nmeNewTermName = "newTermName".N
        open val nmeNewTypeName = "newTypeName".N
        open val nn = "nn".N
        open val noAutoTupling = "noAutoTupling".N
        open val normalize = "normalize".N
        open val `not` = "not".N
        open val not_in = "not in".N
        open val notifyAll_ = "notifyAll".N
        open val notify_ = "notify".N
        open val null_ = "null".N
        open val ofDim = "ofDim".N
        open val on = "on".N
        open val only = "only".N
        open val onlyCapability = "onlyCapability".N
        open val opaque = "opaque".N
        open val open = "open".N
        open val `or` = "or".N
        open val ordinal = "ordinal".N
        open val ordinalDollar = "$ordinal".N
        open val ordinalDollar_ = "_$ordinal".N
        open val origin = "origin".N
        open val parameters = "parameters".N
        open val parts = "parts".N
        open val pass = "pass".N
        open val postfixOps = "postfixOps".N
        open val prefix = "prefix".N
        open val processEscapes = "processEscapes".N
        open val productArity = "productArity".N
        open val productElement = "productElement".N
        open val productElementName = "productElementName".N
        open val productIterator = "productIterator".N
        open val productPrefix = "productPrefix".N
        open val quotes = "quotes".N
        open val r = "r".N
        open val raw_ = "raw".N
        open val readOnlyCapability = "readOnlyCapability".N
        open val rd = "rd".N
        open val refl = "refl".N
        open val reflect = "reflect".N
        open val reflectiveSelectable = "reflectiveSelectable".N
        open val reify = "reify".N
        open val releaseFence = "releaseFence".N
        open val retains = "retains".N
        open val retainsByName = "retainsByName".N
        open val retainsCap = "retainsCap".N
        open val rootMirror = "rootMirror".N
        open val run = "run".N
        open val runOrElse = "runOrElse".N
        open val runtime = "runtime".N
        open val runtimeChecked = "runtimeChecked".N
        open val runtimeClass = "runtimeClass".N
        open val runtimeMirror = "runtimeMirror".N
        open val s = "s".N
        open val sameElements = "sameElements".N
        open val scala = "scala".N
        open val selectDynamic = "selectDynamic".N
        open val selectOverloadedMethod = "selectOverloadedMethod".N
        open val selectTerm = "selectTerm".N
        open val selectType = "selectType".N
        open val _self_ = "self".N
        open val separationChecking = "separationChecking".N
        open val seqToArray = "seqToArray".N
        open val setAccessible = "setAccessible".N
        open val setAnnotations = "setAnnotations".N
        open val setSymbol = "setSymbol".N
        open val setType = "setType".N
        open val setTypeSignature = "setTypeSignature".N
        open val spread = "spread".N
        open val standardInterpolator = "standardInterpolator".N
        open val staticClass = "staticClass".N
        open val staticModule = "staticModule".N
        open val staticPackage = "staticPackage".N
        open val strictEquality = "strictEquality".N
        open val synchronized_ = "synchronized".N
        open val tag = "tag".N
        open val tail = "tail".N
        open val `then` = "then".N
        open val this_ = "this".N
        open val thisPrefix = "thisPrefix".N
        open val throw_ = "throw".N
        open val throws = "throws".N
        open val toArray = "toArray".N
        open val toList = "toList".N
        open val toTuple = "toTuple".N
        open val toObjectArray = "toObjectArray".N
        open val toSeq = "toSeq".N
        open val toString_ = "toString".N
        open val toTypeConstructor = "toTypeConstructor".N
        open val tpe = "tpe".N
        open val tracked = "tracked".N
        open val transparent = "transparent".N
        open val tree = "tree".N
        open val true_ = "true".N
        open val tupled = "tupled".N
        open val typedProductIterator = "typedProductIterator".N
        open val typeTagToManifest = "typeTagToManifest".N
        open val unapply = "unapply".N
        open val unapplySeq = "unapplySeq".N
        open val unbox = "unbox".N
        open val universe = "universe".N
        open val unsafeNulls = "unsafeNulls".N
        open val update = "update".N
        open val updateDynamic = "updateDynamic".N
        open val `uses` = "uses".N
        open val `using` = "using".N
        open val value = "value".N
        open val valueOf = "valueOf".N
        open val fromOrdinal = "fromOrdinal".N
        open val values = "values".N
        open val view_ = "view".N
        open val varargGetter = "varargGetter".N
        open val wait_ = "wait".N
        open val wildcardType = "wildcardType".N
        open val withFilter = "withFilter".N
        open val withFilterIfRefutable = "withFilterIfRefutable$".N
        open val withNames = "withNames".N
        open val witness = "witness".N
        open val WorksheetWrapper = "WorksheetWrapper".N
        open val wrap = "wrap".N
        open val writeReplace = "writeReplace".N
        open val readResolve = "readResolve".N
        open val zero = "zero".N
        open val zip = "zip".N
        open val `++` = "++".N
        open val nothingRuntimeClass = "scala.runtime.Nothing$".N
        open val nullRuntimeClass = "scala.runtime.Null$".N
        open val synthSwitch = "$synthSwitch".N
        open val _scope = "$scope".N
        open val nothingClass = "Nothing$".N
        open val nullClass = "Null$".N

        open val falseModuleClassNames: Set[N] =
            Set(nothingClass, nullClass, nothingRuntimeClass, nullRuntimeClass)

        # unencoded operators
        object raw:
            inline val AMP = "&".N
            inline val BANG = "!".N
            inline val BAR = "|".N
            inline val DOLLAR = "$".N
            inline val GE = ">=".N
            inline val LAMBDA = "λ".N
            inline val LE = "<=".N
            inline val MINUS = "-".N
            inline val NE = "!=".N
            inline val PLUS = "+".N
            inline val SLASH = "/".N
            inline val STAR = "*".N
            inline val TILDE = "~".N
            # kind-projector compat symbols
            inline val MINUS_STAR = "-*".N
            inline val PLUS_STAR = "+*".N
            inline val MINUS_USCORE = "-_".N
            inline val PLUS_USCORE = "+_".N
            val isUnary: Set[Name | Null] = Set(MINUS, PLUS, TILDE, BANG)

        object specializedTypeNames:
            inline val Boolean = "Z".N
            inline val Byte = "B".N
            inline val Char = "C".N
            inline val Short = "S".N
            inline val Int = "I".N
            inline val Long = "J".N
            inline val Float = "F".N
            inline val Double = "D".N
            inline val Void = "V".N
            inline val Object = "L".N
            inline val prefix = "$m".N
            inline val separator = "c".N
            inline val suffix = "$sp".N

        # value-conversion methods
        open val toByte = "toByte".N
        open val toShort = "toShort".N
        open val toChar = "toChar".N
        open val toInt = "toInt".N
        open val toLong = "toLong".N
        open val toFloat = "toFloat".N
        open val toDouble = "toDouble".N
        # primitive operation methods for structural types mostly
        # overlap with the above, but not for these two.
        open val toCharacter = "toCharacter".N
        open val toInteger = "toInteger".N
        # ASCII names for operators
        open val ADD = "+".N
        open val AND = "&".N
        open val ASR = ">>".N
        open val DIV = "/".N
        open val EQ = "==".N
        open val EQL = "=".N
        open val GE = ">=".N
        open val GT = ">".N
        open val HASHHASH = "##".N
        open val LE = "<=".N
        open val LSL = "<<".N
        open val LSR = ">>>".N
        open val LT = "<".N
        open val MINUS = "-".N
        open val MOD = "%".N
        open val MUL = "*".N
        open val NE = "!=".N
        open val OR = "|".N
        open val PLUS = ADD  # technically redundant, but ADD looks funny with MINUS
        open val SUB = MINUS  # ... as does SUB with PLUS
        open val XOR = "^".N
        open val ZAND = "&&".N
        open val ZOR = "||".N
        open val PUREARROW = "->".N
        open val PURECTXARROW = "?->".N
        # unary operators
        open val UNARY_PREFIX = "unary_".N
        open val UNARY_~ = "unary_~".N
        open val UNARY_+ = "unary_+".N
        open val UNARY_- = "unary_-".N
        open val UNARY_! = "unary_!".N
        # Grouped here so Cleanup knows what tests to perform.
        open val CommonOpNames: Set[Name] = Set(OR, XOR, AND, EQ, NE)
        open val ConversionNames: Set[Name] = Set(toByte, toChar, toDouble, toFloat, toInt, toLong, toShort)
        open val BooleanOpNames: Set[Name] = Set(ZOR, ZAND, UNARY_!) ++ CommonOpNames

        open val NumberOpNames: Set[Name] =
            (Set(ADD, SUB, MUL, DIV, MOD, LSL, LSR, ASR, LT, LE, GE, GT) ++ Set(UNARY_+, UNARY_-, UNARY_!) ++ ConversionNames ++ CommonOpNames)

        open val add = "add".N
        open val complement = "complement".N
        open val divide = "divide".N
        open val multiply = "multiply".N
        open val negate = "negate".N
        open val positive = "positive".N
        open val shiftLogicalRight = "shiftLogicalRight".N
        open val shiftSignedLeft = "shiftSignedLeft".N
        open val shiftSignedRight = "shiftSignedRight".N
        open val subtract = "subtract".N
        open val takeAnd = "takeAnd".N
        open val takeConditionalAnd = "takeConditionalAnd".N
        open val takeConditionalOr = "takeConditionalOr".N
        open val takeModulo = "takeModulo".N
        open val takeNot = "takeNot".N
        open val takeOr = "takeOr".N
        open val takeRight = "takeRight".N
        open val takeXor = "takeXor".N
        open val testEqual = "testEqual".N
        open val testGreaterOrEqualThan = "testGreaterOrEqualThan".N
        open val testGreaterThan = "testGreaterThan".N
        open val testLessOrEqualThan = "testLessOrEqualThan".N
        open val testLessThan = "testLessThan".N
        open val testNotEqual = "testNotEqual".N
        open val isBoxedNumberOrBoolean = "isBoxedNumberOrBoolean".N
        open val isBoxedNumber = "isBoxedNumber".N

    open class ScalaTermNames extends ScalaNames[TermName]:
        extension (s: String) open def N: TermName = termName(s)

        open def syntheticParamName(i: Int): TermName =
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

        open def productAccessorName(j: Int): TermName =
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

        open def localDummyName(clazz: Symbol)(using Context): TermName =
            termName(str.LOCALDUMMY_PREFIX + clazz.name + ">")

        open def newBitmapName(bitmapPrefix: TermName, n: Int): TermName = bitmapPrefix ++ n.toString
        open def selectorName(n: Int): TermName = productAccessorName(n + 1)

        object primitive:
            val arrayApply: TermName = "[]apply".N
            val arrayUpdate: TermName = "[]update".N
            val arrayLength: TermName = "[]length".N
            val names: Set[Name] = Set(arrayApply, arrayUpdate, arrayLength)

        open def isPrimitiveName(name: Name): Boolean = primitive.names.contains(name)

    open class ScalaTypeNames extends ScalaNames[TypeName]:
        extension (s: String) open def N: TypeName = typeName(s)
        open def syntheticTypeParamName(i: Int): TypeName = ("X" + i).N
        val Conforms: TypeName = encode("<:<")
        val Uninstantiated: TypeName = "?$".N
        open val JFunctionPrefix: Seq[TypeName] = (0 `to` 2).map(i => s"scala.runtime.java8.JFunction{i}".N)
        open val JProcedure: Seq[TypeName] = (0 `to` 22).map(i => s"scala.runtime.function.JProcedure{i}".N)

    abstract class JavaNames[N <: Name] extends DefinedNames[N]:
        val ABSTRACTkw = kw("abstract".N)
        val ASSERTkw = kw("assert".N)
        val BOOLEANkw = kw("boolean".N)
        val BREAKkw = kw("break".N)
        val BYTEkw = kw("byte".N)
        val CASEkw = kw("case".N)
        val CATCHkw = kw("catch".N)
        val CHARkw = kw("char".N)
        val CLASSkw = kw("class".N)
        val CONSTkw = kw("const".N)
        val CONTINUEkw = kw("continue".N)
        val DEFAULTkw = kw("default".N)
        val DOkw = kw("do".N)
        val DOUBLEkw = kw("double".N)
        val ELSEkw = kw("else".N)
        val ENUMkw = kw("enum".N)
        val EXTENDSkw = kw("extends".N)
        val FALSEkw = kw("false".N)
        val FINALkw = kw("final".N)
        val FINALLYkw = kw("finally".N)
        val FLOATkw = kw("float".N)
        val FORkw = kw("for".N)
        val IFkw = kw("if".N)
        val GOTOkw = kw("goto".N)
        val IMPLEMENTSkw = kw("implements".N)
        val IMPORTkw = kw("import".N)
        val INSTANCEOFkw = kw("instanceof".N)
        val INTkw = kw("int".N)
        val INTERFACEkw = kw("interface".N)
        val LONGkw = kw("long".N)
        val NATIVEkw = kw("native".N)
        val NEWkw = kw("new".N)
        val PACKAGEkw = kw("package".N)
        val PRIVATEkw = kw("private".N)
        val PROTECTEDkw = kw("protected".N)
        val PUBLICkw = kw("public".N)
        val RETURNkw = kw("return".N)
        val SHORTkw = kw("short".N)
        val STATICkw = kw("static".N)
        val STRICTFPkw = kw("strictfp".N)
        val SUPERkw = kw("super".N)
        val SWITCHkw = kw("switch".N)
        val SYNCHRONIZEDkw = kw("synchronized".N)
        val THISkw = kw("this".N)
        val THROWkw = kw("throw".N)
        val THROWSkw = kw("throws".N)
        val TRANSIENTkw = kw("transient".N)
        val TRUEkw = kw("true".N)
        val TRYkw = kw("try".N)
        val VOIDkw = kw("void".N)
        val VOLATILEkw = kw("volatile".N)
        val WHILEkw = kw("while".N)
        inline val RECORDid = "record".N
        inline val VARid = "var".N
        inline val YIELDid = "yield".N
        inline val BoxedBoolean = "java.lang.Boolean".N
        inline val BoxedByte = "java.lang.Byte".N
        inline val BoxedCharacter = "java.lang.Character".N
        inline val BoxedDouble = "java.lang.Double".N
        inline val BoxedFloat = "java.lang.Float".N
        inline val BoxedInteger = "java.lang.Integer".N
        inline val BoxedLong = "java.lang.Long".N
        inline val BoxedNumber = "java.lang.Number".N
        inline val BoxedShort = "java.lang.Short".N
        inline val Class = "java.lang.Class".N
        inline val IOOBException = "java.lang.IndexOutOfBoundsException".N
        inline val InvTargetException = "java.lang.reflect.InvocationTargetException".N
        inline val MethodAsObject = "java.lang.reflect.Method".N
        inline val NPException = "java.lang.NullPointerException".N
        inline val Object = "java.lang.Object".N
        inline val String = "java.lang.String".N
        inline val Throwable = "java.lang.Throwable".N
        inline val ForName = "forName".N
        inline val GetCause = "getCause".N
        inline val GetClass = "getClass".N
        inline val GetClassLoader = "getClassLoader".N
        inline val GetComponentType = "getComponentType".N
        inline val GetMethod = "getMethod".N
        inline val Invoke = "invoke".N
        inline val JavaLang = "java.lang".N
        inline val BeanProperty = "scala.beans.BeanProperty".N
        inline val BooleanBeanProperty = "scala.beans.BooleanBeanProperty".N
        inline val JavaSerializable = "java.io.Serializable".N

    open class JavaTermNames extends JavaNames[TermName]:
        extension (s: String) open def N: TermName = termName(s)

    open class JavaTypeNames extends JavaNames[TypeName]:
        extension (s: String) open def N: TypeName = typeName(s)

    val nme: ScalaTermNames = new ScalaTermNames
    val tpnme: ScalaTypeNames = new ScalaTypeNames
    val jnme: JavaTermNames = new JavaTermNames
    val jtpnme: JavaTypeNames = new JavaTypeNames
