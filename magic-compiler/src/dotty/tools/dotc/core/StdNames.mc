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
        #[protected]# def fromName(name: Name): N = name.toString.N
        private val kws = mutable.Set.empty[N]

        #[protected]# def kw(name: N): N =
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
        val ANON_CLASS = str.ANON_CLASS.N
        val ANON_FUN = str.ANON_FUN.N
        val BITMAP_PREFIX = "bitmap$".N  # @darkdimius: $bitmap? Also, the next 4 names are unused.
        val BITMAP_NORMAL = BITMAP_PREFIX  # initialization bitmap for public/protected lazy vals
        val BITMAP_TRANSIENT = s"{BITMAP_PREFIX}trans$".N  # initialization bitmap for transient lazy vals
        val BITMAP_CHECKINIT = s"{BITMAP_PREFIX}init$".N  # initialization bitmap for checkinit values
        val BITMAP_CHECKINIT_TRANSIENT = s"{BITMAP_PREFIX}inittrans$".N  # initialization bitmap for transient checkinit values
        val DEFAULT_GETTER = str.DEFAULT_GETTER.N
        val DEFAULT_GETTER_INIT = "$lessinit$greater".N
        val DO_WHILE_PREFIX = "doWhile$".N
        val DOLLAR_VALUES = "$values".N
        val DOLLAR_NEW = "$new".N
        val EMPTY = "".N
        val EMPTY_PACKAGE = "<empty>".N
        val EXCEPTION_RESULT_PREFIX = "exceptionResult".N
        val EXPAND_SEPARATOR = str.EXPAND_SEPARATOR.N
        val IMPORT = "<import>".N
        val MODULE_SUFFIX = str.MODULE_SUFFIX.N
        val OPS_PACKAGE = "<special-ops>".N
        val OVERLOADED = "<overloaded>".N
        val PACKAGE = "package".N
        val PACKAGE_INFO = "package-info".N
        val ROOT = "<root>".N
        val SPEC = "$spec".N
        val SPECIALIZED_SUFFIX = "$sp".N
        val SUPER_PREFIX = "super$".N
        val WHILE_PREFIX = "while$".N
        val DEFAULT_EXCEPTION_NAME = "ex$".N
        val INITIALIZER_PREFIX = "initial$".N
        val BOUNDTYPE_ANNOT = "$boundType$".N
        val QUOTE = "'".N
        val TYPE_QUOTE = "type_'".N
        val TRAIT_SETTER_SEPARATOR = str.TRAIT_SETTER_SEPARATOR.N
        val AMBIGUOUS = "/* ambiguous */".N
        val MISSING = "/* missing */".N
        # value types (and AnyRef) are all used as terms as well
        # as (at least) arguments to the @specialize annotation.
        val Boolean = "Boolean".N
        val Byte = "Byte".N
        val Char = "Char".N
        val Double = "Double".N
        val Float = "Float".N
        val Int = "Int".N
        val Long = "Long".N
        val Short = "Short".N
        val Unit = "Unit".N

        val ScalaValueNames: _root_.scala.List[N] =
            _root_.scala.List(Byte, Char, Short, Int, Long, Float, Double, Boolean, Unit)

        # some types whose companions we utilize
        val AnyRef = "AnyRef".N
        val Array = "Array".N
        val List = "List".N
        val Seq = "Seq".N
        val Symbol = "Symbol".N
        val ClassTag = "ClassTag".N
        val classTag = "classTag".N
        val WeakTypeTag = "WeakTypeTag".N
        val TypeTag = "TypeTag".N
        val typeTag = "typeTag".N
        val Expr = "Expr".N
        val String = "String".N
        val Option = "Option".N
        val Annotation = "Annotation".N
        # fictions we use as both types and terms
        val ERROR = "<error>".N
        val NO_NAME = "<none>".N  # formerly NOSYMBOL
        val WILDCARD = "_".N
        # ----- Type names -----------------------------------------

        val BYNAME_PARAM_CLASS = "<byname>".N
        val EQUALS_PATTERN = "<equals>".N
        val LOCAL_CHILD = "<local child>".N
        val REPEATED_PARAM_CLASS = "<repeated>".N
        val WILDCARD_STAR = "_*".N
        val REIFY_TREECREATOR_PREFIX = "$treecreator".N
        val REIFY_TYPECREATOR_PREFIX = "$typecreator".N
        val Any = "Any".N
        val AnyKind = "AnyKind".N
        val AnyVal = "AnyVal".N
        val ExprApi = "ExprApi".N
        val Mirror = "Mirror".N
        val Nothing = "Nothing".N
        val NotNull = "NotNull".N
        val Null = "Null".N
        val Object = "Object".N
        val FlexibleType = "<FlexibleType>".N
        val FromJavaObject = "<FromJavaObject>".N
        val Record = "Record".N
        val Product = "Product".N
        val PartialFunction = "PartialFunction".N
        val PrefixType = "PrefixType".N
        val Serializable = "Serializable".N
        val Singleton = "Singleton".N
        val Throwable = "Throwable".N
        val IOOBException = "IndexOutOfBoundsException".N
        val FunctionXXL = "FunctionXXL".N
        val Abs = "Abs".N
        val And = "&&".N
        val BitwiseAnd = "BitwiseAnd".N
        val BitwiseOr = "BitwiseOr".N
        val Div = "/".N
        val Equals = "==".N
        val Ge = ">=".N
        val Gt = ">".N
        val IsConst = "IsConst".N
        val Le = "<=".N
        val Length = "Length".N
        val Lt = "<".N
        val Matches = "Matches".N
        val Max = "Max".N
        val Min = "Min".N
        val Minus = "-".N
        val Mod = "%".N
        val Negate = "Negate".N
        val Not = "!".N
        val NotEquals = "!=".N
        val NumberOfLeadingZeros = "NumberOfLeadingZeros".N
        val Or = "||".N
        val Plus = "+".N
        val S = "S".N
        val Substring = "Substring".N
        val CharAt = "CharAt".N
        val Times = "*".N
        val ToInt = "ToInt".N
        val ToLong = "ToLong".N
        val ToFloat = "ToFloat".N
        val ToDouble = "ToDouble".N
        val ToString = "ToString".N
        val Xor = "^".N
        val ClassManifest = "ClassManifest".N
        val Enum = "Enum".N
        val Group = "Group".N
        val Tree = "Tree".N
        val Type = "Type".N
        val TypeTree = "TypeTree".N
        val Underlying = "Underlying".N
        # Annotation simple names, used in Namer
        val BeanPropertyAnnot = "BeanProperty".N
        val BooleanBeanPropertyAnnot = "BooleanBeanProperty".N
        val bridgeAnnot = "bridge".N
        # Classfile Attributes
        val AnnotationDefaultATTR = "AnnotationDefault".N
        val BridgeATTR = "Bridge".N
        val CodeATTR = "Code".N
        val ConstantValueATTR = "ConstantValue".N
        val DeprecatedATTR = "Deprecated".N
        val ExceptionsATTR = "Exceptions".N
        val InnerClassesATTR = "InnerClasses".N
        val MethodParametersATTR = "MethodParameters".N
        val LineNumberTableATTR = "LineNumberTable".N
        val LocalVariableTableATTR = "LocalVariableTable".N
        val RecordATTR = "Record".N
        val RuntimeVisibleAnnotationATTR = "RuntimeVisibleAnnotations".N  # RetentionPolicy.RUNTIME.N
        val RuntimeInvisibleAnnotationATTR = "RuntimeInvisibleAnnotations".N  # RetentionPolicy.CLASS.N
        val RuntimeParamAnnotationATTR = "RuntimeVisibleParameterAnnotations".N  # RetentionPolicy.RUNTIME (annotations on parameters).N
        val RuntimeVisibleTypeAnnotationATTR = "RuntimeVisibleTypeAnnotations".N  # RetentionPolicy.RUNTIME (annotations on types).N
        val RuntimeInvisibleTypeAnnotationATTR = "RuntimeInvisibleTypeAnnotations".N  # RetentionPolicy.CLASS (annotations on types).N
        val ScalaATTR = "Scala".N
        val ScalaSignatureATTR = "ScalaSig".N
        val TASTYATTR = "TASTY".N
        val SignatureATTR = "Signature".N
        val SourceFileATTR = "SourceFile".N
        val SyntheticATTR = "Synthetic".N
        val PermittedSubclassesATTR = "PermittedSubclasses".N
        # ----- Term names -----------------------------------------

        # Compiler-internal
        val CBCompanion = "<context-bound-companion>".N
        val CONSTRUCTOR = "<init>".N
        val STATIC_CONSTRUCTOR = "<clinit>".N
        val EVT2U = "evt2u$".N
        val EQEQ_LOCAL_VAR = "eqEqTemp$".N
        val LAZY_FIELD_OFFSET = "OFFSET$".N
        val OOS_EXISTENTIAL = "<out-of-scope-existential>".N
        val OUTER = "$outer".N
        val REFINE_CLASS = "<refinement>".N
        val ROOTPKG = "_root_".N
        val SELF = "$this".N
        val SKOLEM = "<skolem>".N
        val TRAIT_CONSTRUCTOR = "$init$".N
        val TRY_BLOCK = "<try block>".N
        val THROWS = "$throws".N
        val U2EVT = "u2evt$".N
        val ALLARGS = "$allArgs".N
        val UPARROW = "^".N
        val Nil = "Nil".N
        val Predef = "Predef".N
        val BoxedUnit = "BoxedUnit".N
        val x_0 = "x$0".N
        val x_1 = "x$1".N
        val x_2 = "x$2".N
        val x_3 = "x$3".N
        val x_4 = "x$4".N
        val x_5 = "x$5".N
        val x_6 = "x$6".N
        val x_7 = "x$7".N
        val x_8 = "x$8".N
        val x_9 = "x$9".N
        val _1 = "_1".N
        val _2 = "_2".N
        val _3 = "_3".N
        val _4 = "_4".N
        val _5 = "_5".N
        val _6 = "_6".N
        val _7 = "_7".N
        val _8 = "_8".N
        val _9 = "_9".N
        val _10 = "_10".N
        val _11 = "_11".N
        val _12 = "_12".N
        val _13 = "_13".N
        val _14 = "_14".N
        val _15 = "_15".N
        val _16 = "_16".N
        val _17 = "_17".N
        val _18 = "_18".N
        val _19 = "_19".N
        val _20 = "_20".N
        val _21 = "_21".N
        val _22 = "_22".N
        val * = "*".N
        val ? = "?".N
        val ??? = "???".N
        val genericWrapArray = "genericWrapArray".N
        def wrapRefArray = "wrapRefArray".N
        def wrapXArray(clsName: Name) = ("wrap" + clsName + "Array").N
        # Compiler utilized names

        val AnnotatedType = "AnnotatedType".N
        val AppliedTypeTree = "AppliedTypeTree".N
        val ArrayAnnotArg = "ArrayAnnotArg".N
        val CAP = "CAP".N
        val CapSet = "CapSet".N
        val Constant = "Constant".N
        val ConstantType = "ConstantType".N
        val Eql = "Eql".N
        val EnumValue = "EnumValue".N
        val ExistentialTypeTree = "ExistentialTypeTree".N
        val Flag = "Flag".N
        val Fields = "Fields".N
        val From = "From".N
        val Ident = "Ident".N
        val Import = "Import".N
        open val Literal = "Literal".N
        val LiteralAnnotArg = "LiteralAnnotArg".N
        val Matchable = "Matchable".N
        val MatchCase = "MatchCase".N
        val MirroredElemTypes = "MirroredElemTypes".N
        val MirroredElemLabels = "MirroredElemLabels".N
        val MirroredLabel = "MirroredLabel".N
        val MirroredMonoType = "MirroredMonoType".N
        val MirroredType = "MirroredType".N
        val Modifiers = "Modifiers".N
        val NamedTuple = "NamedTuple".N
        val NestedAnnotArg = "NestedAnnotArg".N
        val NoFlags = "NoFlags".N
        val NoPrefix = "NoPrefix".N
        val NoSymbol = "NoSymbol".N
        val NoType = "NoType".N
        val Pair = "Pair".N
        val Ref = "Ref".N
        val RootPackage = "RootPackage".N
        val RootClass = "RootClass".N
        open val Select = "Select".N
        val Self = "Self".N
        val Snippet = "Snippet".N
        val StringContext = "StringContext".N
        val This = "This".N
        val ThisType = "ThisType".N
        val Tuple2 = "Tuple2".N
        val Tuple = "Tuple".N
        val TYPE_ = "TYPE".N
        open val TypeApply = "TypeApply".N
        val TypeRef = "TypeRef".N
        val UNIT = "UNIT".N
        val WitnessNames = "WitnessNames".N
        val acc = "acc".N
        val adhocExtensions = "adhocExtensions".N
        val `and` = "and".N
        val andThen = "andThen".N
        val annotation = "annotation".N
        val any = "any".N
        val any2stringadd = "any2stringadd".N
        val anyClass = "anyClass".N
        val anyHash = "anyHash".N
        val anyValClass = "anyValClass".N
        val append = "append".N
        open val apply = "apply".N
        val applyDynamic = "applyDynamic".N
        val applyDynamicNamed = "applyDynamicNamed".N
        val applyOrElse = "applyOrElse".N
        val args = "args".N
        val argv = "argv".N
        val argGetter = "argGetter".N
        val arrayClass = "arrayClass".N
        val arrayElementClass = "arrayElementClass".N
        val arrayType = "arrayType".N
        val arrayValue = "arrayValue".N
        val array_apply = "array_apply".N
        val array_clone = "array_clone".N
        val array_length = "array_length".N
        val array_update = "array_update".N
        val arraycopy = "arraycopy".N
        val arity = "arity".N
        val `as` = "as".N
        val asTerm = "asTerm".N
        val asModule = "asModule".N
        val asMethod = "asMethod".N
        val asType = "asType".N
        val asClass = "asClass".N
        val asInstanceOf_ = "asInstanceOf".N
        val asInstanceOfPM = "$asInstanceOf$".N
        val assert_ = "assert".N
        val assume_ = "assume".N
        val box = "box".N
        val `break` = "break".N
        val build = "build".N
        val bundle = "bundle".N
        val bytes = "bytes".N
        val canEqual_ = "canEqual".N
        val canEqualAny = "canEqualAny".N
        val caps = "caps".N
        val captureChecking = "captureChecking".N
        val checkInitialized = "checkInitialized".N
        val classOf = "classOf".N
        val classType = "classType".N
        val clone_ = "clone".N
        val cmd = "cmd".N
        val command = "command".N
        val common = "common".N
        val compiletime = "compiletime".N
        val compose = "compose".N
        val conforms_ = "$conforms".N
        val consume = "consume".N
        val contents = "contents".N
        val `continue` = "continue".N
        open val copy = "copy".N
        val create = "create".N
        val currentMirror = "currentMirror".N
        val curried = "curried".N
        val deferred = "deferred".N
        val definitions = "definitions".N
        val delayedInit = "delayedInit".N
        val delayedInitArg = "delayedInit$body".N
        val deprecated = "deprecated".N
        open val derived = "derived".N
        val derives = "derives".N
        val doubleHash = "doubleHash".N
        val dotty = "dotty".N
        val drop = "drop".N
        val dropRight = "dropRight".N
        val dynamics = "dynamics".N
        val elem = "elem".N
        val elems = "elems".N
        val emptyValDef = "emptyValDef".N
        open val end = "end".N
        open val ensureAccessible = "ensureAccessible".N
        val eq = "eq".N
        val eqInstance = "eqInstance".N
        val equalsNumChar = "equalsNumChar".N
        val equalsNumNum = "equalsNumNum".N
        val equalsNumObject = "equalsNumObject".N
        val equals_ = "equals".N
        val erased = "erased".N
        val error = "error".N
        val eval = "eval".N
        val eqlAny = "eqlAny".N
        val ex = "ex".N
        val `except` = "except".N
        open val exclude = "exclude".N
        val exceptCapability = "exceptCapability".N
        val `extension` = "extension".N
        val experimental = "experimental".N
        val f = "f".N
        val false_ = "false".N
        val filter = "filter".N
        val finalize_ = "finalize".N
        val find_ = "find".N
        val flagsFromBits = "flagsFromBits".N
        val flatMap = "flatMap".N
        val floatHash = "floatHash".N
        open val foreach = "foreach".N
        val format = "format".N
        open val fresh = "fresh".N
        val fromDigits = "fromDigits".N
        val fromProduct = "fromProduct".N
        val genericArrayOps = "genericArrayOps".N
        val genericClass = "genericClass".N
        open val get = "get".N
        val getClass_ = "getClass".N
        val getOrElse = "getOrElse".N
        val hasNext = "hasNext".N
        val hashCode_ = "hashCode".N
        val _hashCode_ = "_hashCode".N
        val hash_ = "hash".N
        val head = "head".N
        val help = "help".N
        val higherKinds = "higherKinds".N
        val idx = "idx".N
        val identity = "identity".N
        val implicitConversions = "implicitConversions".N
        val implicitly = "implicitly".N
        val `in` = "in".N
        val initCause = "initCause".N
        val initially = "initially".N
        val inline = "inline".N
        val infix = "infix".N
        open val info = "info".N
        val inlinedEquals = "inlinedEquals".N
        val internal = "internal".N
        val into = "into".N
        open val `is` = "is".N
        val is_not = "is not".N
        val isArray = "isArray".N
        val isDefinedAt = "isDefinedAt".N
        val isDefinedAtImpl = "$isDefinedAt".N
        open val isDefined = "isDefined".N
        open val isEmpty = "isEmpty".N
        val isInstanceOf_ = "isInstanceOf".N
        val isInstanceOfPM = "$isInstanceOf$".N
        val isSameLabelAs = "isSameLabelAs".N
        val java = "java".N
        val key = "key".N
        val label = "label".N
        val lang = "lang".N
        val language = "language".N
        open val length = "length".N
        val lengthCompare = "lengthCompare".N
        val local = "local".N
        val longHash = "longHash".N
        val macroThis = "_this".N
        val magic = "magic".N
        val macroContext = "c".N
        val main = "main".N
        val manifest = "manifest".N
        val ManifestFactory = "ManifestFactory".N
        val manifestToTypeTag = "manifestToTypeTag".N
        open val map = "map".N
        val matchWith = "matchWith".N
        val materializeClassTag = "materializeClassTag".N
        val materializeWeakTypeTag = "materializeWeakTypeTag".N
        val materializeTypeTag = "materializeTypeTag".N
        val maybeCapability = "maybeCapability".N
        val mirror = "mirror".N
        open val moduleClass = "moduleClass".N
        open val name = "name".N
        val nameDollar = "$name".N
        val ne = "ne".N
        val newFreeTerm = "newFreeTerm".N
        val newFreeType = "newFreeType".N
        val newScopeWith = "newScopeWith".N
        open val next = "next".N
        val nmeNewTermName = "newTermName".N
        val nmeNewTypeName = "newTypeName".N
        val nn = "nn".N
        val noAutoTupling = "noAutoTupling".N
        open val normalize = "normalize".N
        val `not` = "not".N
        val not_in = "not in".N
        val notifyAll_ = "notifyAll".N
        val notify_ = "notify".N
        val null_ = "null".N
        val ofDim = "ofDim".N
        val on = "on".N
        val only = "only".N
        val onlyCapability = "onlyCapability".N
        val opaque = "opaque".N
        val open = "open".N
        val `or` = "or".N
        val ordinal = "ordinal".N
        val ordinalDollar = "$ordinal".N
        val ordinalDollar_ = "_$ordinal".N
        val origin = "origin".N
        val parameters = "parameters".N
        val parts = "parts".N
        val pass = "pass".N
        val postfixOps = "postfixOps".N
        open val prefix = "prefix".N
        val processEscapes = "processEscapes".N
        val productArity = "productArity".N
        val productElement = "productElement".N
        val productElementName = "productElementName".N
        val productIterator = "productIterator".N
        open val productPrefix = "productPrefix".N
        val quotes = "quotes".N
        val r = "r".N
        val raw_ = "raw".N
        val readOnlyCapability = "readOnlyCapability".N
        val rd = "rd".N
        val refl = "refl".N
        val reflect = "reflect".N
        val reflectiveSelectable = "reflectiveSelectable".N
        val reify = "reify".N
        val releaseFence = "releaseFence".N
        val retains = "retains".N
        val retainsByName = "retainsByName".N
        val retainsCap = "retainsCap".N
        val rootMirror = "rootMirror".N
        open val run = "run".N
        val runOrElse = "runOrElse".N
        val runtime = "runtime".N
        val runtimeChecked = "runtimeChecked".N
        val runtimeClass = "runtimeClass".N
        val runtimeMirror = "runtimeMirror".N
        val s = "s".N
        val sameElements = "sameElements".N
        val scala = "scala".N
        val selectDynamic = "selectDynamic".N
        val selectOverloadedMethod = "selectOverloadedMethod".N
        val selectTerm = "selectTerm".N
        val selectType = "selectType".N
        val _self_ = "self".N
        val separationChecking = "separationChecking".N
        val seqToArray = "seqToArray".N
        val setAccessible = "setAccessible".N
        val setAnnotations = "setAnnotations".N
        val setSymbol = "setSymbol".N
        val setType = "setType".N
        val setTypeSignature = "setTypeSignature".N
        val spread = "spread".N
        val standardInterpolator = "standardInterpolator".N
        val staticClass = "staticClass".N
        val staticModule = "staticModule".N
        val staticPackage = "staticPackage".N
        val strictEquality = "strictEquality".N
        val synchronized_ = "synchronized".N
        val tag = "tag".N
        val tail = "tail".N
        val `then` = "then".N
        val this_ = "this".N
        val thisPrefix = "thisPrefix".N
        val throw_ = "throw".N
        val throws = "throws".N
        val toArray = "toArray".N
        open val toList = "toList".N
        val toTuple = "toTuple".N
        val toObjectArray = "toObjectArray".N
        val toSeq = "toSeq".N
        val toString_ = "toString".N
        val toTypeConstructor = "toTypeConstructor".N
        val tpe = "tpe".N
        val tracked = "tracked".N
        val transparent = "transparent".N
        open val tree = "tree".N
        val true_ = "true".N
        val tupled = "tupled".N
        val typedProductIterator = "typedProductIterator".N
        val typeTagToManifest = "typeTagToManifest".N
        val unapply = "unapply".N
        val unapplySeq = "unapplySeq".N
        val unbox = "unbox".N
        val universe = "universe".N
        val unsafeNulls = "unsafeNulls".N
        open val update = "update".N
        val updateDynamic = "updateDynamic".N
        val `uses` = "uses".N
        val `using` = "using".N
        open val value = "value".N
        val valueOf = "valueOf".N
        val fromOrdinal = "fromOrdinal".N
        val values = "values".N
        val view_ = "view".N
        val varargGetter = "varargGetter".N
        val wait_ = "wait".N
        val wildcardType = "wildcardType".N
        val withFilter = "withFilter".N
        val withFilterIfRefutable = "withFilterIfRefutable$".N
        val withNames = "withNames".N
        val witness = "witness".N
        val WorksheetWrapper = "WorksheetWrapper".N
        val wrap = "wrap".N
        val writeReplace = "writeReplace".N
        val readResolve = "readResolve".N
        val zero = "zero".N
        val zip = "zip".N
        val `++` = "++".N
        val nothingRuntimeClass = "scala.runtime.Nothing$".N
        val nullRuntimeClass = "scala.runtime.Null$".N
        val synthSwitch = "$synthSwitch".N
        val _scope = "$scope".N
        val nothingClass = "Nothing$".N
        val nullClass = "Null$".N

        val falseModuleClassNames: Set[N] =
            Set(nothingClass, nullClass, nothingRuntimeClass, nullRuntimeClass)

        # unencoded operators
        object raw:
            val AMP = "&".N
            val BANG = "!".N
            val BAR = "|".N
            val DOLLAR = "$".N
            val GE = ">=".N
            val LAMBDA = "λ".N
            val LE = "<=".N
            val MINUS = "-".N
            val NE = "!=".N
            val PLUS = "+".N
            val SLASH = "/".N
            val STAR = "*".N
            val TILDE = "~".N
            # kind-projector compat symbols
            val MINUS_STAR = "-*".N
            val PLUS_STAR = "+*".N
            val MINUS_USCORE = "-_".N
            val PLUS_USCORE = "+_".N
            val isUnary: Set[Name | Null] = Set(MINUS, PLUS, TILDE, BANG)

        object specializedTypeNames:
            val Boolean = "Z".N
            val Byte = "B".N
            val Char = "C".N
            val Short = "S".N
            val Int = "I".N
            val Long = "J".N
            val Float = "F".N
            val Double = "D".N
            val Void = "V".N
            val Object = "L".N
            val prefix = "$m".N
            val separator = "c".N
            val suffix = "$sp".N

        # value-conversion methods
        val toByte = "toByte".N
        val toShort = "toShort".N
        val toChar = "toChar".N
        val toInt = "toInt".N
        val toLong = "toLong".N
        val toFloat = "toFloat".N
        val toDouble = "toDouble".N
        # primitive operation methods for structural types mostly
        # overlap with the above, but not for these two.
        val toCharacter = "toCharacter".N
        val toInteger = "toInteger".N
        # ASCII names for operators
        val ADD = "+".N
        val AND = "&".N
        val ASR = ">>".N
        val DIV = "/".N
        val EQ = "==".N
        val EQL = "=".N
        val GE = ">=".N
        val GT = ">".N
        val HASHHASH = "##".N
        val LE = "<=".N
        val LSL = "<<".N
        val LSR = ">>>".N
        val LT = "<".N
        val MINUS = "-".N
        val MOD = "%".N
        val MUL = "*".N
        val NE = "!=".N
        val OR = "|".N
        val PLUS = ADD  # technically redundant, but ADD looks funny with MINUS
        val SUB = MINUS  # ... as does SUB with PLUS
        val XOR = "^".N
        val ZAND = "&&".N
        val ZOR = "||".N
        val PUREARROW = "->".N
        val PURECTXARROW = "?->".N
        # unary operators
        val UNARY_PREFIX = "unary_".N
        val UNARY_~ = "unary_~".N
        val UNARY_+ = "unary_+".N
        val UNARY_- = "unary_-".N
        val UNARY_! = "unary_!".N
        # Grouped here so Cleanup knows what tests to perform.
        val CommonOpNames: Set[Name] = Set(OR, XOR, AND, EQ, NE)
        val ConversionNames: Set[Name] = Set(toByte, toChar, toDouble, toFloat, toInt, toLong, toShort)
        val BooleanOpNames: Set[Name] = Set(ZOR, ZAND, UNARY_!) ++ CommonOpNames

        val NumberOpNames: Set[Name] =
            (Set(ADD, SUB, MUL, DIV, MOD, LSL, LSR, ASR, LT, LE, GE, GT) ++ Set(UNARY_+, UNARY_-, UNARY_!) ++ ConversionNames ++ CommonOpNames)

        open val add = "add".N
        val complement = "complement".N
        val divide = "divide".N
        val multiply = "multiply".N
        val negate = "negate".N
        val positive = "positive".N
        val shiftLogicalRight = "shiftLogicalRight".N
        val shiftSignedLeft = "shiftSignedLeft".N
        val shiftSignedRight = "shiftSignedRight".N
        val subtract = "subtract".N
        val takeAnd = "takeAnd".N
        val takeConditionalAnd = "takeConditionalAnd".N
        val takeConditionalOr = "takeConditionalOr".N
        val takeModulo = "takeModulo".N
        val takeNot = "takeNot".N
        val takeOr = "takeOr".N
        val takeRight = "takeRight".N
        val takeXor = "takeXor".N
        val testEqual = "testEqual".N
        val testGreaterOrEqualThan = "testGreaterOrEqualThan".N
        val testGreaterThan = "testGreaterThan".N
        val testLessOrEqualThan = "testLessOrEqualThan".N
        val testLessThan = "testLessThan".N
        val testNotEqual = "testNotEqual".N
        val isBoxedNumberOrBoolean = "isBoxedNumberOrBoolean".N
        val isBoxedNumber = "isBoxedNumber".N

    open class ScalaTermNames extends ScalaNames[TermName]:
        extension (s: String) def N: TermName = termName(s)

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
            val arrayApply: TermName = "[]apply".N
            val arrayUpdate: TermName = "[]update".N
            val arrayLength: TermName = "[]length".N
            val names: Set[Name] = Set(arrayApply, arrayUpdate, arrayLength)

        def isPrimitiveName(name: Name): Boolean = primitive.names.contains(name)

    open class ScalaTypeNames extends ScalaNames[TypeName]:
        extension (s: String) def N: TypeName = typeName(s)
        def syntheticTypeParamName(i: Int): TypeName = ("X" + i).N
        val Conforms: TypeName = encode("<:<")
        val Uninstantiated: TypeName = "?$".N
        val JFunctionPrefix: Seq[TypeName] = (0 `to` 2).map(i => s"scala.runtime.java8.JFunction{i}".N)
        val JProcedure: Seq[TypeName] = (0 `to` 22).map(i => s"scala.runtime.function.JProcedure{i}".N)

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
        val RECORDid = "record".N
        val VARid = "var".N
        val YIELDid = "yield".N
        val BoxedBoolean = "java.lang.Boolean".N
        val BoxedByte = "java.lang.Byte".N
        val BoxedCharacter = "java.lang.Character".N
        val BoxedDouble = "java.lang.Double".N
        val BoxedFloat = "java.lang.Float".N
        val BoxedInteger = "java.lang.Integer".N
        val BoxedLong = "java.lang.Long".N
        val BoxedNumber = "java.lang.Number".N
        val BoxedShort = "java.lang.Short".N
        val Class = "java.lang.Class".N
        val IOOBException = "java.lang.IndexOutOfBoundsException".N
        val InvTargetException = "java.lang.reflect.InvocationTargetException".N
        val MethodAsObject = "java.lang.reflect.Method".N
        val NPException = "java.lang.NullPointerException".N
        val Object = "java.lang.Object".N
        val String = "java.lang.String".N
        val Throwable = "java.lang.Throwable".N
        val ForName = "forName".N
        val GetCause = "getCause".N
        val GetClass = "getClass".N
        val GetClassLoader = "getClassLoader".N
        val GetComponentType = "getComponentType".N
        val GetMethod = "getMethod".N
        val Invoke = "invoke".N
        val JavaLang = "java.lang".N
        val BeanProperty = "scala.beans.BeanProperty".N
        val BooleanBeanProperty = "scala.beans.BooleanBeanProperty".N
        val JavaSerializable = "java.io.Serializable".N

    class JavaTermNames extends JavaNames[TermName]:
        extension (s: String) def N: TermName = termName(s)

    class JavaTypeNames extends JavaNames[TypeName]:
        extension (s: String) def N: TypeName = typeName(s)

    val nme: ScalaTermNames = new ScalaTermNames
    val tpnme: ScalaTypeNames = new ScalaTypeNames
    val jnme: JavaTermNames = new JavaTermNames
    val jtpnme: JavaTypeNames = new JavaTypeNames
