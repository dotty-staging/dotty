# package dotty.tools
# package dotc
# package core
# package classfile
from dotty.tools.tasty import UnpickleException
from Contexts import *
from Symbols import *
from Types import *
from Names import *
from StdNames import *
from NameOps import *
from Scopes import *
from Decorators import *
from SymDenotations import *
from unpickleScala2.Scala2Unpickler import *
from Constants import *
from Annotations import *
from util.Spans import *
from Phases import *
from ast import tpd, untpd
from ast.tpd import *
from dotty.tools.dotc.classpath import ClassPath
from util import *
from java.io import IOException
from java.lang.Integer import toHexString
from scala.collection import immutable
from scala.collection import mutable
from scala.collection.mutable import ListBuffer, ArrayBuffer
from scala.annotation import switch
from typer.Checking import checkNonCyclic
from io import AbstractFile
from dotty.tools.dotc.config import Printers
from scala.compiletime import uninitialized

object ClassfileParser:
    object Header:
        opaque type Version = Long

        object Version:
            val Unknown: Version = -1

            def brokenVersionAddendum(classfileVersion: Version): String =
                if classfileVersion.exists:
                    val (maj, min) = (classfileVersion.majorVersion, classfileVersion.minorVersion)
                    val scalaVersion = config.Properties.versionNumberString
                    s" (version {maj}.{min}),\n            |  please check the JDK compatibility of your Scala version ({scalaVersion})"
                else: ""

            def apply(major: Int, minor: Int): Version = (major.toLong << 32) | (minor.toLong & 4294967295)

            extension (version: Version):
                def exists: Boolean = version != Unknown
                def majorVersion: Int = (version >> 32).toInt
                def minorVersion: Int = (version & 4294967295).toInt

    from ClassfileConstants import *

    trait Embedded
    """ Marker trait for unpicklers that can be embedded in classfiles."""

    object NoEmbedded extends Embedded
    """ Indicate that there is nothing to unpickle and the corresponding symbols can
       be invalidated.
    """

    def cook(using Context): TypeMap =
        """ Replace raw types with wildcard applications"""
        new TypeMap:
            def apply(tp: Type): Type =
                match tp:
                case (tp: TypeRef) if tp.symbol.typeParams.nonEmpty:
                    AppliedType(tp, tp.symbol.typeParams.map(Function.const(TypeBounds.empty)))
                case AppliedType(tycon, args) as tp:
                    # disregard tycon itself, but map over it to visit the prefix
                    tp.derivedAppliedType(mapOver(tycon), args.mapConserve(self))
                case TempPolyType(_, tpe) as tp:
                    val tpe1 = self(tpe)
                    if (tpe1 `eq` tpe): tp else: tp.copy(tpe = tpe1)
                case TempClassInfoType(parents, _, _) as tp:
                    val parents1 = parents.mapConserve(self)
                    if (parents `eq` parents1): tp else: tp.copy(parentTypes = parents1)
                case _: mapOver(tp)

    private[classfile] def parseHeader(classfile: AbstractFile)(using `in`: DataReader): Header.Version =
        val magic = `in`.nextInt
        if (magic != JAVA_MAGIC):
            raise:
                new IOException(s"class file '{classfile}' has wrong magic number 0x{toHexString(magic)}, should be 0x{toHexString(JAVA_MAGIC)}")
        val minorVersion = `in`.nextChar.toInt
        val majorVersion = `in`.nextChar.toInt
        if ((majorVersion < JAVA_MAJOR_VERSION) or ((majorVersion == JAVA_MAJOR_VERSION) and (minorVersion < JAVA_MINOR_VERSION))):
            raise:
                new IOException(s"class file '{classfile}' has unknown version {majorVersion}.{minorVersion}, should be at least {JAVA_MAJOR_VERSION}.{JAVA_MINOR_VERSION}")
        Header.Version(majorVersion, minorVersion)

    trait AbstractConstantPool(using `in`: DataReader):
        #[protected]# val len = `in`.nextChar
        #[protected]# val starts = new Array[Int](len)
        #[protected]# val values = new Array[AnyRef | Null](len)
        #[protected]# val internalized = new Array[NameOrString](len)
        var i := 1
        while (i < starts.length):
            starts(i) := `in`.bp
            i += 1
            match (`in`.nextByte.toInt: @switch):
            case CONSTANT_UTF8 | CONSTANT_UNICODE: `in`.skip(`in`.nextChar)
            case CONSTANT_CLASS | CONSTANT_STRING | CONSTANT_METHODTYPE | CONSTANT_MODULE | CONSTANT_PACKAGE:
                `in`.skip(2)
            case CONSTANT_METHODHANDLE: `in`.skip(3)
            case CONSTANT_FIELDREF | CONSTANT_METHODREF | CONSTANT_INTFMETHODREF | CONSTANT_NAMEANDTYPE | CONSTANT_INTEGER | CONSTANT_FLOAT | CONSTANT_INVOKEDYNAMIC | CONSTANT_DYNAMIC:
                `in`.skip(4)
            case CONSTANT_LONG | CONSTANT_DOUBLE:
                `in`.skip(8)
                i += 1
            case _: errorBadTag(`in`.bp - 1)

        def getName(index: Int)(using `in`: DataReader): NameOrString =
            """ Return the name found at given index."""
            if (index <= 0 or len <= index): errorBadIndex(index)
            match values(index).runtimeChecked:
            case (name: NameOrString): name
            case None:
                val start = starts(index)
                if (`in`.getByte(start).toInt != CONSTANT_UTF8): errorBadTag(start)
                val len = `in`.getChar(start + 1).toInt
                val name = new NameOrString(`in`.getUTF(start + 1, len + 2))
                values(index) := name
                name

        def getExternalName(index: Int)(using `in`: DataReader): NameOrString =
            """ Return the name found at given index in the constant pool, with '/' replaced by '.'."""
            if (index <= 0 or len <= index): errorBadIndex(index)
            if (internalized(index) == None):
                internalized(index) := new NameOrString(getName(index).value.replace("/", "."))
            internalized(index)

        def getClassSymbol(index: Int)(using ctx: Context, `in`: DataReader): Symbol

        def getClassName(index: Int)(using `in`: DataReader): NameOrString =
            """ Return the external name of the class info structure found at 'index'.
                Use 'getClassSymbol' if the class is sure to be a top-level class.
            """
            val start = starts(index)
            if (`in`.getByte(start).toInt != CONSTANT_CLASS): errorBadTag(start)
            getExternalName(`in`.getChar(start + 1))

        def getClassOrArrayType(index: Int)(using ctx: Context, `in`: DataReader): Type
        """ Return the type of a class constant entry. Since
            arrays are considered to be class types, they might
            appear as entries in 'newarray' or 'cast' opcodes.
        """

        def getType(index: Int, isVarargs: Boolean = False)(using Context, DataReader): Type

        def getSuperClass(index: Int)(using Context, DataReader): Symbol =
            assert(index != 0, "attempt to parse java.lang.Object from classfile")
            getClassSymbol(index)

        def getConstant(index: Int)(using ctx: Context, `in`: DataReader): Constant =
            if (index <= 0 or len <= index): errorBadIndex(index)
            var value := values(index)
            if (value `eq` None):
                val start = starts(index)
                value :=
                    match (`in`.getByte(start).toInt: @switch):
                    case CONSTANT_STRING: Constant(getName(`in`.getChar(start + 1).toInt).value)
                    case CONSTANT_INTEGER: Constant(`in`.getInt(start + 1))
                    case CONSTANT_FLOAT: Constant(`in`.getFloat(start + 1))
                    case CONSTANT_LONG: Constant(`in`.getLong(start + 1))
                    case CONSTANT_DOUBLE: Constant(`in`.getDouble(start + 1))
                    case CONSTANT_CLASS: getClassOrArrayType(index).typeSymbol
                    case _: errorBadTag(start)
                values(index) := value
            match value.runtimeChecked:
            case (ct: Constant): ct
            case (cls: Symbol): Constant(cls.typeRef)
            case (arr: Type): Constant(arr)

        private def getSubArray(bytes: Array[Byte]): Array[Byte] =
            val decodedLength = ByteCodecs.decode(bytes)
            val arr = new Array[Byte](decodedLength)
            System.arraycopy(bytes, 0, arr, 0, decodedLength)
            arr

        def getBytes(index: Int)(using `in`: DataReader): Array[Byte] =
            if (index <= 0 or len <= index): errorBadIndex(index)
            var value := values(index).asInstanceOf[Array[Byte]]
            if (value `eq` None):
                val start = starts(index)
                if (`in`.getByte(start).toInt != CONSTANT_UTF8): errorBadTag(start)
                val len = `in`.getChar(start + 1)
                val bytes = new Array[Byte](len)
                `in`.getBytes(start + 3, bytes)
                value := getSubArray(bytes)
                values(index) := value
            value

        def getBytes(indices: List[Int])(using `in`: DataReader): Array[Byte] =
            assert(not indices.isEmpty, indices)
            var value := values(indices.head).asInstanceOf[Array[Byte]]
            if (value `eq` None):
                val bytesBuffer = ArrayBuffer.empty[Byte]
                for index in indices:
                    if (index <= 0 or self[AbstractConstantPool].len <= index): errorBadIndex(index)
                    val start = starts(index)
                    if (`in`.getByte(start).toInt != CONSTANT_UTF8): errorBadTag(start)
                    val len = `in`.getChar(start + 1)
                    val buf = new Array[Byte](len)
                    `in`.getBytes(start + 3, buf)
                    bytesBuffer ++= buf
                value := getSubArray(bytesBuffer.toArray)
                values(indices.head) := value
            value

        #[protected]# def errorBadIndex(index: Int)(using `in`: DataReader) =
            raise new RuntimeException("bad constant pool index: " + index + " at pos: " + `in`.bp)
        """ Throws an exception signaling a bad constant index."""

        #[protected]# def errorBadTag(start: Int)(using `in`: DataReader) =
            raise new RuntimeException("bad constant pool tag " + `in`.getByte(start) + " at byte " + start)
        """ Throws an exception signaling a bad tag at given address."""

    #[protected]# class NameOrString(val value: String):
        private var _name: SimpleName | Null := None

        def name: SimpleName =
            if (_name == None): _name := termName(value)
            _name.nn

class ClassfileParser(classfile: AbstractFile, classRoot: ClassDenotation, moduleRoot: ClassDenotation)(ictx: Context):
    from ClassfileConstants import *
    from ClassfileParser import *
    private val staticModule: Symbol = moduleRoot.sourceModule(using ictx)
    private val instanceScope: MutableScope = newScope(0)  # the scope of all instance definitions
    private val staticScope: MutableScope = newScope(0)  # the scope of all static definitions
    private var pool: ConstantPool := uninitialized  # the classfile's constant pool
    private var currentClassName: SimpleName := uninitialized  # JVM name of the current class
    private var classTParams: Map[Name, Symbol] := Map.empty
    # descriptors of the constructors with the ACC_VARARGS flag, see `tpnme.RecordATTR`
    private var varargsConstructors: Set[String] := Set.empty
    private val Scala2UnpicklingMode = Mode.Scala2Unpickling
    private var classfileVersion: Header.Version := Header.Version.Unknown
    classRoot.info := NoLoader().withDecls(instanceScope)
    moduleRoot.info := NoLoader().withDecls(staticScope).withSourceModule(staticModule)
    private def currentIsTopLevel(using Context) = classRoot.owner.`is`(Flags.PackageClass)

    private def mismatchError(className: SimpleName) =
        raise:
            new IOException(s"class file '{classfile.path}' has location not matching its contents: contains class {className}")

    def run()(using Context): Option[Embedded] =
        try:
            #[implicit]# val reader = new DataReader(classfile)
            report.debuglog("[class] >> " + classRoot.fullName)
            classfileVersion := parseHeader(classfile)
            self.pool := new ConstantPool
            val res = parseClass()
            self.pool := None.asInstanceOf[ConstantPool]  # deinit for GC
            res
        except RuntimeException as e:
            if (ctx.debug): e.printStackTrace()

            val addendum =
                match e:
                case (_: UnpickleException): ""
                case _: Header.Version.brokenVersionAddendum(classfileVersion)

            raise:
                new IOException(i"  class file {classfile.path} is broken{addendum},\n          |  reading aborted with {e.getClass}:\n          |  {Option(e.getMessage).getOrElse("")}")

    def classNameToSymbol(name: Name)(using Context): Symbol =
        """ Return the class symbol of the given name."""
        val nameStr = name.toString
        match innerClasses.get(nameStr):
        case Some(entry): innerClasses.classSymbol(entry)
        case `None`:
            def lookupTopLevel(): Symbol = requiredClass(name)
            # For inner classes we usually don't get to this branch: `innerClasses.classSymbol` already returns the symbol
            # of the inner class based on the InnerClass table. However, if the classfile is missing the
            # InnerClass entry for `name`, it might still be that there exists an inner symbol (because
            # some other classfile _does_ have an InnerClass entry for `name`). In this case, we want to
            # return the actual inner symbol (C.D, with owner C), not the top-level symbol C$D. This is
            # what the logic below is for (see scala/bug#9937 / lampepfl/dotty#12086).
            val split = nameStr.lastIndexOf("$")
            if split < 0 or split >= nameStr.length - 1: lookupTopLevel()
            else:
                val outerNameStr = nameStr.substring(0, split)
                val innerNameStr = nameStr.substring(split + 1, nameStr.length)
                val outerSym = classNameToSymbol(outerNameStr.toTypeName)
                match outerSym.denot.infoOrCompleter:
                case (_: StubInfo):
                    # If the outer class C cannot be found, look for a top-level class C$D
                    lookupTopLevel()
                case _:
                    # We have a java-defined class name C$D and look for a member D of C. But we don't know if
                    # D is declared static or not, so we have to search both in class C and its companion.
                    val innerName = innerNameStr.toTypeName

                    val r =
                        if outerSym `eq` classRoot.symbol:
                            instanceScope.lookup(innerName).orElse(staticScope.lookup(innerName))
                        else:
                            outerSym.info.member(innerName).orElse(outerSym.asClass.companionModule.info.member(innerName)).symbol

                    r.orElse(lookupTopLevel())

    var sawPrivateConstructor: Boolean := False

    def parseClass()(using ctx: Context, `in`: DataReader): Option[Embedded] =
        val jflags = `in`.nextChar
        val isAnnotation = hasAnnotation(jflags)
        val sflags = classTranslation.flags(jflags)
        val isEnum = (jflags & JAVA_ACC_ENUM) != 0
        val nameIdx = `in`.nextChar
        currentClassName := pool.getClassName(nameIdx).name
        if (currentIsTopLevel and currentClassName != classRoot.fullName.toSimpleName and currentClassName != classRoot.fullName.encode.toSimpleName):
            mismatchError(currentClassName)
        addEnclosingTParams()

        def parseParents: List[Type] =
            """ Parse parents for Java classes. For Scala, return AnyRef, since the real type will be unpickled.
                Updates the read pointer of 'in'.
            """
            val superType =
                val superClass = `in`.nextChar
                # Treat these interfaces as universal traits
                if classRoot.symbol == defn.ComparableClass or classRoot.symbol == defn.JavaCloneableClass or classRoot.symbol == defn.JavaSerializableClass:
                    defn.AnyType
                else: pool.getSuperClass(superClass).typeRef

            val ifaceCount = `in`.nextChar
            val ifaces = List.fill(ifaceCount.toInt)(pool.getSuperClass(`in`.nextChar).typeRef)
            superType :: ifaces

        val result = unpickleOrParseInnerClasses()
        if (result.isEmpty):
            var classInfo: Type := TempClassInfoType(parseParents, instanceScope, classRoot.symbol)
            # might be reassigned by later parseAttributes
            val staticInfo = TempClassInfoType(List(), staticScope, moduleRoot.symbol)
            enterOwnInnerClasses()
            classRoot.setFlag(sflags)
            moduleRoot.setFlag(Flags.JavaDefined | Flags.ModuleClassCreationFlags)
            val privateWithin = getPrivateWithin(jflags)
            if privateWithin.exists:
                classRoot.setPrivateWithin(privateWithin)
                moduleRoot.setPrivateWithin(privateWithin)
                moduleRoot.sourceModule.setPrivateWithin(privateWithin)
            for _ in 0 `until` `in`.nextChar: parseMember(method = False)
            for _ in 0 `until` `in`.nextChar: parseMember(method = True)
            classRoot.registerCompanion(moduleRoot.symbol)
            moduleRoot.registerCompanion(classRoot.symbol)
            setClassInfo(moduleRoot, staticInfo, fromScala2 = False)
            classInfo := parseAttributes(classRoot.symbol).complete(classInfo)
            if (isAnnotation):
                # classInfo must be a TempClassInfoType and not a TempPolyType,
                # because Java annotations cannot have type parameters.
                addAnnotationConstructor(classInfo.asInstanceOf[TempClassInfoType])
            setClassInfo(classRoot, classInfo, fromScala2 = False)
            NamerOps.addConstructorProxies(moduleRoot.classSymbol)
        else if (result.contains(NoEmbedded)):
            for sym in List(moduleRoot.sourceModule, moduleRoot.symbol, classRoot.symbol):
                classRoot.owner.asClass.delete(sym)
                sym.markAbsent()
        result

    def addEnclosingTParams()(using Context): Unit =
        """ Add type parameters of enclosing classes"""
        var sym := classRoot.owner
        while (sym.isClass and not sym.`is`(Flags.ModuleClass)):
            for tparam in sym.typeParams: classTParams := classTParams.updated(tparam.name, tparam)
            sym := sym.owner

    def parseMember(method: Boolean)(using ctx: Context, `in`: DataReader): Unit =
        val start = indexCoord(`in`.bp)
        val jflags = `in`.nextChar

        val sflags =
            if (method): Flags.Method | methodTranslation.flags(jflags) else: fieldTranslation.flags(jflags)

        val preName = pool.getName(`in`.nextChar)
        if (not sflags.isOneOf(Flags.PrivateOrArtifact) or preName.name == nme.CONSTRUCTOR):
            val sig = pool.getExternalName(`in`.nextChar).value
            if preName.name == nme.CONSTRUCTOR and (jflags & JAVA_ACC_VARARGS) != 0: varargsConstructors += sig
            val completer = MemberCompleter(preName.name, jflags, sig)

            val member =
                newSymbol(
                    getOwner(jflags),
                    preName.name,
                    sflags,
                    completer,
                    getPrivateWithin(jflags),
                    coord = start
                )

            completer.attrCompleter := parseAttributes(member)
            getScope(jflags).enter(member)
        else:
            `in`.nextChar  # info
            skipAttributes()

    class MemberCompleter(name: SimpleName, jflags: Int, sig: String) extends LazyType:
        var attrCompleter: AttributeCompleter | Null := None

        def complete(denot: SymDenotation)(using Context): Unit =
            val attrCompleter = self.attrCompleter
            assert(attrCompleter != None, "complete was called but attrCompleter was not set")
            val sym = denot.symbol
            val isEnum = (jflags & JAVA_ACC_ENUM) != 0
            val isNative = (jflags & JAVA_ACC_NATIVE) != 0
            val isTransient = (jflags & JAVA_ACC_TRANSIENT) != 0
            val isVolatile = (jflags & JAVA_ACC_VOLATILE) != 0
            val isConstructor = name `eq` nme.CONSTRUCTOR

            def normalizeConstructorParams() =
                """ Strip leading outer param from constructor and trailing access tag for
                    private inner constructors.
                """
                match innerClasses.get(currentClassName.toString):
                case Some(entry) if not isStatic(entry.jflags):
                    val MethodTpe(paramNames, paramTypes, resultType) as mt = (denot.info: @unchecked)
                    var normalizedParamNames := paramNames.tail
                    var normalizedParamTypes := paramTypes.tail
                    if ((jflags & JAVA_ACC_SYNTHETIC) != 0):
                        # SI-7455 strip trailing dummy argument ("access constructor tag") from synthetic constructors which
                        # are added when an inner class needs to access a private constructor.
                        normalizedParamNames := paramNames.dropRight(1)
                        normalizedParamTypes := paramTypes.dropRight(1)
                    denot.info := mt.derivedLambdaType(normalizedParamNames, normalizedParamTypes, resultType)
                case _: ()

            def normalizeConstructorInfo() =
                """ Make return type of constructor be the enclosing class type,
                    and make constructor type polymorphic in the type parameters of the class
                """
                val rt = classRoot.typeRef.appliedTo(classRoot.typeParams.map(_.typeRef))

                def resultType(tpe: Type): Type =
                    match tpe:
                    case MethodType(paramNames) as mt: mt.derivedLambdaType(paramNames, mt.paramInfos, rt)
                    case (pt: PolyType): pt.derivedLambdaType(pt.paramNames, pt.paramInfos, resultType(pt.resType))

                denot.info := resultType(denot.info)
                addConstructorTypeParams(denot)

            val isVarargs = denot.`is`(Flags.Method) and (jflags & JAVA_ACC_VARARGS) != 0
            denot.info := sigToType(sig, isVarargs = isVarargs)
            if (isConstructor): normalizeConstructorParams()
            if isNative:
                attrCompleter.annotations ::= Annotation.deferredSymAndTree(defn.NativeAnnot)(New(defn.NativeAnnot.typeRef, Nil))
            if isTransient:
                attrCompleter.annotations ::= Annotation.deferredSymAndTree(defn.TransientAnnot)(New(defn.TransientAnnot.typeRef, Nil))
            if isVolatile:
                attrCompleter.annotations ::= Annotation.deferredSymAndTree(defn.VolatileAnnot)(New(defn.VolatileAnnot.typeRef, Nil))
            denot.info := translateTempPoly(attrCompleter.complete(denot.info, isVarargs))
            if (isConstructor): normalizeConstructorInfo()
            if (ctx.explicitNulls):
                denot.info := ImplicitNullInterop.nullifyMember(denot.symbol, denot.info, isEnum)
            # seal java enums
            if (isEnum):
                val enumClass = sym.owner.linkedClass
                if (not enumClass.exists):
                    report.warning:
                        em"no linked class for java enum {sym} in {sym.owner}. A referencing class file might be missing an InnerClasses entry."
                else:
                    if (not enumClass.`is`(Flags.Sealed)): enumClass.setFlag(Flags.AbstractSealed)
                    enumClass.addAnnotation(Annotation.Child(sym, NoSpan))

    def constantTagToType(tag: Int)(using Context): Type =
        match (tag: @switch):
        case BYTE_TAG: defn.ByteType
        case CHAR_TAG: defn.CharType
        case DOUBLE_TAG: defn.DoubleType
        case FLOAT_TAG: defn.FloatType
        case INT_TAG: defn.IntType
        case LONG_TAG: defn.LongType
        case SHORT_TAG: defn.ShortType
        case VOID_TAG: defn.UnitType
        case BOOL_TAG: defn.BooleanType

    def convertTo(ct: Constant, pt: Type)(using Context): Constant =
        """ As specified in https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.16.1,
            an annotation argument of type boolean, byte, char or short will
            be represented as a CONSTANT_INTEGER, so we need to convert it to
            produce a correctly-typed tree. We need to do this each time the
            constant is accessed instead of storing the result of the
            conversion in the `values` cache, because the same constant might
            be used for annotation arguments of different type.
        """
        if (pt `eq` defn.BooleanType) and ct.tag == IntTag: Constant(ct.value != 0)
        else:
            val cst = ct.convertTo(pt)
            assert(cst != None, i"Cannot convert constant {ct} to type {pt}")
            cst

    private def sigToType(sig: String, owner: Symbol | Null = None, isVarargs: Boolean = False)(using Context): Type =
        var index := 0
        val end = sig.length

        def accept(ch: Char): Unit =
            assert(sig(index) == ch, (sig(index), ch))
            index += 1

        def subName(isDelimiter: Char => Boolean): SimpleName =
            val start = index
            while (not isDelimiter(sig(index))): index += 1
            termName(sig.slice(start, index))

        var tparams := classTParams

        def typeParamCompleter(start: Int) =
            new LazyType:
                def complete(denot: SymDenotation)(using Context): Unit =
                    val savedIndex = index
                    try:
                        index := start
                        denot.info :=
                            checkNonCyclic(#[ we need the checkNonCyclic call to insert LazyRefs for F-bounded cycles ]# denot.symbol, sig2typeBounds(tparams, skiptvs = False), reportErrors = False)
                    finally: index := savedIndex

        # Warning: sigToType contains nested completers which might be forced in a later run!
        # So local methods need their own ctx parameters.
        def sig2type(skiptvs: Boolean, isParent: Boolean = False)(using Context): Type =
            val tag = sig(index)
            index += 1
            match (tag: @switch):
            case "L":
                def innerType(symbol: Symbol): Type =
                    """ A type representation where inner classes become `A#B` instead of `A.this.B` (like with `typeRef`)

                        Note: the symbol must not be nested in a generic class.
                    """
                    if symbol.`is`(Flags.Package): symbol.thisType
                    else if symbol.isType: TypeRef(innerType(symbol.owner), symbol)
                    else: raise new RuntimeException("unexpected term symbol " + symbol)

                def processTypeArgs(tp: Type): Type =
                    match tp:
                    case (tp: TypeRef):
                        if (sig(index) == "<"):
                            accept("<")
                            val argsBuf = if (skiptvs): None else: new ListBuffer[Type]
                            while (sig(index) != ">"):
                                val arg =
                                    match sig(index):
                                    case ("+" | "-" | "*") as variance:
                                        index += 1
                                        match variance:
                                        case "+": TypeBounds.upper(sig2type(skiptvs))
                                        case "-":
                                            val argTp = sig2type(skiptvs)
                                            # Interpret `sig2type` returning `Any` as "no bounds";
                                            # morally equivalent to TypeBounds.empty, but we're representing Java code, so use FromJavaObjectType as the upper bound
                                            if (argTp.typeSymbol == defn.AnyClass): TypeBounds.upper(defn.FromJavaObjectType)
                                            else: TypeBounds(argTp, defn.FromJavaObjectType)
                                        case "*": TypeBounds.upper(defn.FromJavaObjectType)
                                    case _: sig2type(skiptvs, isParent)

                                if (argsBuf != None): argsBuf += arg
                            accept(">")
                            if (argsBuf == None): tp else: AppliedType(tp, argsBuf.toList)
                        else: tp
                    case tp:
                        assert(sig(index) != "<", tp)
                        tp

                val classSym = classNameToSymbol(subName(c => c == ";" or c == "<"))

                val classTpe =
                    if (classSym `eq` defn.ObjectClass): defn.FromJavaObjectType else: innerType(classSym)

                var tpe := processTypeArgs(classTpe)
                while (sig(index) == "."):
                    accept(".")
                    val name = subName(c => c == ";" or c == "<" or c == ".").toTypeName

                    # Java allows for certain cyclic signatures, so we must too.
                    # If we are already in a class, we manually lookup instead of
                    # tpe.select to avoid cyclic errors. See #26646
                    val tp =
                        if tpe.typeSymbol `eq` classRoot.symbol:
                            # classRoot is being completed - we have to use classRoot's instanceScope
                            # e.g. case: `class CyclicSignature<S extends CyclicSignature<S>.Nested>`
                            val member = instanceScope.lookup(name)
                            if member.exists: TypeRef(tpe, member) else: tpe.select(name)
                        else if tpe.typeSymbol.isContainedIn(classRoot.symbol):
                            # classRoot is completed - using .info is safe
                            # e.g. case: `class CyclicSignature<S extends CyclicSignature<S>.Nested.Deeper>`
                            val member = tpe.typeSymbol.info.decls.lookup(name)
                            if member.exists: TypeRef(tpe, member) else: tpe.select(name)
                        else:
                            # non-cyclic case
                            tpe.select(name)

                    tpe := processTypeArgs(tp)
                accept(";")
                tpe
            case ARRAY_TAG:
                while ("0" <= sig(index) and sig(index) <= "9"): index += 1
                val elemtp = sig2type(skiptvs)
                defn.ArrayOf(elemtp.translateJavaArrayElementType)
            case "(":
                def isMethodEnd(i: Int) = sig(i) == ")"
                def isArray(i: Int) = sig(i) == "["

                def isRepeatedParam(i: Int): Boolean =
                    """ Is this a repeated parameter type?
                        This is true if we're in a vararg method and this is the last parameter.
                    """
                    if not isVarargs: return False
                    var cur := i
                    # Repeated parameters are represented as arrays
                    if not isArray(cur): return False
                    # Handle nested arrays: int[]...
                    while isArray(cur): cur += 1
                    # Simple check to see if we're the last parameter: there should be no
                    # array in the signature until the method end.
                    while not isMethodEnd(cur):
                        if isArray(cur): return False
                        cur += 1
                    True
                end isRepeatedParam

                val paramtypes = new ListBuffer[Type]
                var paramnames := new ListBuffer[TermName]
                while not isMethodEnd(index):
                    paramnames += nme.syntheticParamName(paramtypes.length)
                    paramtypes += local:
                        if isRepeatedParam(index):
                            index += 1
                            val elemType = sig2type(skiptvs = False)
                            # `ElimRepeated` is responsible for correctly erasing this.
                            defn.RepeatedParamType.appliedTo(elemType)
                        else: sig2type(skiptvs = False)
                index += 1
                val restype = sig2type(skiptvs = False)
                MethodType(paramnames.toList, paramtypes.toList, restype)
            case "T":
                val n = subName(";".==).toTypeName
                index += 1
                if (skiptvs): defn.AnyType
                else:
                    match tparams.get(n):
                    case Some(tp): tp.typeRef
                    case `None`:
                        # Generic type parameters can be declared in the parent class's type signature, e.g., `class Y$1 extends Y<T>`,
                        # when the parent is a local class of a generic method, e.g., `<T> Y<T> y() { return new Y<T>() { ... } }`
                        assert(
                            isParent and owner != None,
                            s"Unknown key {n} for sig = {sig}, owner = {owner}, classTparams = {classTParams}, tparams = {tparams}"
                        )

                        val s =
                            newSymbol(
                                owner,
                                n,
                                owner.typeParamCreationFlags,
                                typeParamCompleter(index),
                                coord = indexCoord(index)
                            )

                        if (owner.isClass): owner.asClass.enter(s)
                        tparams += (n, s)
                        s.typeRef
            case tag: constantTagToType(tag)

        # sig2type(tparams, skiptvs)

        def sig2typeBounds(tparams: immutable.Map[Name, Symbol], skiptvs: Boolean)(using Context): Type =
            val ts = new ListBuffer[Type]
            while (sig(index) == ":"):
                index += 1
                if (sig(index) != ":"):  # guard against empty class bound
                    val tp = sig2type(skiptvs)
                    if (not skiptvs): ts += cook(tp)
            if (not skiptvs):
                val bound = if ts.isEmpty: defn.AnyType else: ts.reduceLeft(AndType.apply)
                TypeBounds.upper(bound)
            else: NoType

        val newTParams = new ListBuffer[Symbol]
        if (sig(index) == "<"):
            assert(owner != None)
            index += 1
            val start = index
            while (sig(index) != ">"):
                val tpname = subName(":".==).toTypeName

                val s =
                    newSymbol(
                        owner,
                        tpname,
                        owner.typeParamCreationFlags,
                        typeParamCompleter(index),
                        coord = indexCoord(index)
                    )

                if (owner.isClass): owner.asClass.enter(s)
                tparams := tparams + ((tpname, s))
                sig2typeBounds(tparams, skiptvs = True)
                newTParams += s
            index += 1
        val ownTypeParams = newTParams.toList.asInstanceOf[List[TypeSymbol]]

        val tpe =
            if ((owner == None) or not owner.isClass): sig2type(skiptvs = False)
            else:
                classTParams := tparams
                val parents = new ListBuffer[Type]
                while (index < end): parents += sig2type(skiptvs = False, isParent = True)  # here the variance doesn't matter
                TempClassInfoType(parents.toList, instanceScope, owner)

        if (ownTypeParams.isEmpty): tpe else: TempPolyType(ownTypeParams, tpe)

    # sigToType

    class EnumTag(sig: String, name: NameOrString):
        def toTree(using ctx: Context): untpd.Tree =
            val enumClassTp = sigToType(sig)
            val enumModuleClass = enumClassTp.classSymbol.companionModule
            val tmref = TermRef(enumModuleClass.termRef, name.name)
            untpd.TypedSplice(ref(tmref))

    def parseAnnotArg(skip: Boolean = False)(using ctx: Context, `in`: DataReader): Option[untpd.Tree | EnumTag] =
        # If we encounter an empty array literal, we need the type of the corresponding
        # parameter to properly type it, but that would require forcing the annotation
        # early. To avoid this we store annotation arguments as untyped trees

        # ... but constants need to actually be typed with a ConstantType, so we
        # can't rely on type inference, and type them early.
        def lit(c: Constant): untpd.Tree = untpd.TypedSplice(tpd.Literal(c))
        val tag = `in`.nextByte.toChar
        val index = `in`.nextChar
        match tag:
        case STRING_TAG: if (skip): `None` else: Some(lit(Constant(pool.getName(index).value)))
        case BOOL_TAG | BYTE_TAG | CHAR_TAG | SHORT_TAG:
            if (skip): `None`
            else:
                val constant = convertTo(pool.getConstant(index), constantTagToType(tag))
                Some(lit(constant))
        case INT_TAG | LONG_TAG | FLOAT_TAG | DOUBLE_TAG:
            if (skip): `None` else: Some(lit(pool.getConstant(index)))
        case CLASS_TAG: if (skip): `None` else: Some(lit(Constant(pool.getType(index))))
        case ENUM_TAG:
            val sig = pool.getExternalName(index).value
            val enumCaseName = pool.getName(`in`.nextChar)
            if (skip): `None` else: Some(EnumTag(sig, enumCaseName))
        case ARRAY_TAG:
            val arr = new ArrayBuffer[untpd.Tree]
            var hasError := False
            for i in 0 `until` index:
                match parseAnnotArg(skip):
                case Some(c: untpd.Tree): arr += c
                case Some(tag: EnumTag): arr += tag.toTree
                case `None`: hasError := True
            if (hasError): `None`
            else if (skip): `None`
            else:
                val elems = arr.toList
                Some(untpd.JavaSeqLiteral(elems, untpd.TypeTree()))
        case ANNOTATION_TAG: parseAnnotation(index, skip).map(_.untpdTree)

    class ClassfileAnnotation(annotType: Type, lazyArgs: List[(NameOrString, untpd.Tree | EnumTag)]) extends LazyAnnotation:
        private def args(using Context): List[untpd.Tree] =
            lazyArgs.map:
                case (name, tree: untpd.Tree): untpd.NamedArg(name.name, tree).withSpan(NoSpan)
                case (name, tag: EnumTag): untpd.NamedArg(name.name, tag.toTree).withSpan(NoSpan)

        #[protected]# var mySym: Symbol | (Context ?=> Symbol) | Null :=
            (ctx: Context) ?=> annotType.classSymbol

        #[protected]# var myTree: Tree | (Context ?=> Tree) | Null :=
            (ctx: Context) ?=> untpd.resolveConstructor(annotType, args)

        def untpdTree(using Context): untpd.Tree = untpd.New(untpd.TypeTree(annotType), List(args))

    def parseAnnotation(attrNameIndex: Char, skip: Boolean = False)(using ctx: Context, `in`: DataReader): Option[ClassfileAnnotation] =
        """ Parse and return a single annotation.  If it is malformed,
            return None.
        """
        try:
            val attrType = pool.getType(attrNameIndex.toInt)
            val nargs = `in`.nextChar.toInt
            val argbuf = new ListBuffer[(NameOrString, untpd.Tree | EnumTag)]
            var hasError := False
            for i in 0 `until` nargs:
                val name = pool.getName(`in`.nextChar)
                match parseAnnotArg(skip):
                case Some(arg): argbuf += (name, arg)
                case `None`: hasError := not skip
            match attrType:
            case (tp: TypeRef) if tp.denot.infoOrCompleter.isInstanceOf[StubInfo]:
                if tp.symbol.fullName.toString == defn.JdkInternalValueBasedAnnotCtSymName and defn.JdkInternalValueBasedAnnot.exists:
                    Some(ClassfileAnnotation(defn.JdkInternalValueBasedAnnot.typeRef, Nil))
                else:
                    # Silently ignore missing annotation classes like javac
                    if ctx.debug:
                        report.warning:
                            em"Error while parsing annotations in {classfile}: annotation class {tp} not present on classpath"
                    `None`
            case _: if (hasError or skip): `None` else: Some(ClassfileAnnotation(attrType, argbuf.toList))
        except FatalError as f: raise f
        except Exception as ex:
            # don't eat fatal errors, they mean a class was not found

            # We want to be robust when annotations are unavailable, so the very least
            # we can do is warn the user about the exception
            # There was a reference to ticket 1135, but that is outdated: a reference to a class not on
            # the classpath would *not* end up here. A class not found is signaled
            # with a `FatalError` exception, handled above. Here you'd end up after a NPE (for example),
            # and that should never be swallowed silently.
            report.warning(em"Caught: {ex} while parsing annotations in {classfile}")
            if (ctx.debug): ex.printStackTrace()
            `None`  # ignore malformed annotations

    class AttributeCompleter(sym: Symbol):
        """ A completer for attributes

            Top-level classes complete attributes eagerly, while members complete lazily.

            @note We cannot simply store the bytes of attributes, as the bytes may
            contain references to the constant pool, where the constants are loaded
            lazily.
        """
        var sig: String | Null := None
        var constant: Constant | Null := None
        var exceptions: List[NameOrString] := Nil
        var annotations: List[Annotation] := Nil
        var namedParams: Map[Int, TermName] := Map.empty
        var permittedSubclasses: List[NameOrString] := Nil
        var typeAnnotations: List[TypeAnnotation] := Nil

        def complete(tp: Type, isVarargs: Boolean = False)(using Context): Type =
            val updatedType =
                val sig = self.sig
                if sig == None: tp
                else:
                    val newType = sigToType(sig, sym, isVarargs)
                    if (ctx.debug and ctx.verbose):
                        Printers.debug.println("" + sym + "; signature = " + sig + " type = " + newType)
                    newType

            val newType =
                val constant = self.constant
                if constant != None:
                    val ct = convertTo(constant, updatedType)
                    if ct != None: ConstantType(ct) else: updatedType
                else: updatedType

            annotations.foreach(annot => sym.addAnnotation(annot))
            exceptions.foreach: ex =>
                val cls = getClassSymbol(ex.name)
                sym.addAnnotation(ThrowsAnnotation(cls.asClass))
            # The children of a Java enum are its enum constants, registered in `MemberCompleter`.
            # javac lists the anonymous classes of constants with bodies as permitted subclasses
            # of the (implicitly sealed) enum class; they must not be registered as children,
            # otherwise a match on the constants would be reported as non-exhaustive.
            if not sym.flagsUNSAFE.`is`(Flags.Enum):
                permittedSubclasses.foreach: child =>
                    sym.addAnnotation:
                        Annotation.deferredSymAndTree(defn.ChildAnnot):
                            # It's important to fetch this symbol in the deferred tree function,
                            # since otherwise it may create cycles, e.g.,
                            # A extends from B which also permits C which also extends from D which permits A
                            val cls = getClassSymbol(child.name)
                            New(defn.ChildAnnot.typeRef.appliedTo(cls.owner.thisType.select(cls.name, cls)), Nil).withSpan:
                                NoSpan

            def fillInParamNames(t: Type): Type =
                match t:
                case MethodType(oldp) as mt if namedParams.nonEmpty:
                    mt.derivedLambdaType(List.tabulate(oldp.size)(n => namedParams.getOrElse(n, oldp(n))))
                case (pt: PolyType) if namedParams.nonEmpty:
                    pt.derivedLambdaType(pt.paramNames, pt.paramInfos, fillInParamNames(pt.resultType))
                case _: t

            val cookedType = cook.apply(fillInParamNames(newType))
            typeAnnotations.foldLeft(cookedType)((tp, annot) => annot.addTo(tp))

    class TypeAnnotation(target: Int, paramIndex: Int, path: List[(Int, Int)], annot: Annotation):
        """ A type annotation on (a part of) the type of a field or method (JVMS 4.7.20)

            @param target      the annotated type: `TA_FIELD` for the type of a field, `TA_METHOD_RETURN` for the
                               result type of a method, or `TA_METHOD_FORMAL_PARAMETER` for one of its parameter types
            @param paramIndex  the index of the parameter, if `target` is `TA_METHOD_FORMAL_PARAMETER`
            @param path        the steps to the annotated part of the type, as pairs of kind and type argument index
        """
        def addTo(tp: Type)(using Context): Type =
            if ImplicitNullInterop.isNullnessAnnot(annot): addToMember(tp) else: tp
        """ Add this annotation to `tp`, the type of the annotated member. Only nullness annotations
            are kept, to be interpreted by `ImplicitNullInterop`. The annotation is also dropped if its
            path does not match the shape of the type.
        """

        private def addToMember(tp: Type)(using Context): Type =
            match tp:
            case TempPolyType(_, tpe) as tp: tp.copy(tpe = addToMember(tpe))
            case (tp: MethodType):
                if target == TA_METHOD_RETURN: tp.derivedLambdaType(resType = annotate(tp.resType, path))
                else if target == TA_METHOD_FORMAL_PARAMETER and paramIndex < tp.paramInfos.length:
                    tp.derivedLambdaType(paramInfos = tp.paramInfos.updated(paramIndex, annotate(tp.paramInfos(paramIndex), path)))
                else: tp
            case (_: ConstantType): tp
            case _: if target == TA_FIELD: annotate(tp, path) else: tp

        private def annotate(tp: Type, path: List[(Int, Int)])(using Context): Type =
            match path:
            case Nil: AnnotatedType(tp, annot)
            case (kind, argIndex) :: path1:
                match tp:
                case AppliedType(tycon, elem :: Nil) as tp if kind == TYPE_PATH_ARRAY and (tp.isRef(defn.ArrayClass) or tp.isRepeatedParam):
                    tp.derivedAppliedType(tycon, annotate(elem, path1) :: Nil)
                case AppliedType(tycon, args) as tp if kind == TYPE_PATH_TYPE_ARGUMENT and argIndex < args.length:
                    tp.derivedAppliedType(tycon, args.updated(argIndex, annotate(args(argIndex), path1)))
                case (tp: TypeBounds) if kind == TYPE_PATH_WILDCARD_BOUND:
                    if tp.lo.isExactlyNothing: tp.derivedTypeBounds(tp.lo, annotate(tp.hi, path1))
                    else: tp.derivedTypeBounds(annotate(tp.lo, path1), tp.hi)
                case _ if kind == TYPE_PATH_NESTED:
                    # The path goes from an outer class to an inner class, but we don't
                    # distinguish them: we conservatively annotate the inner class.
                    annotate(tp, path1)
                case _: tp

    def parseAttributes(sym: Symbol)(using ctx: Context, `in`: DataReader): AttributeCompleter =
        val res = new AttributeCompleter(sym)

        def parseAttribute(): Unit =
            val attrName = pool.getName(`in`.nextChar).name.toTypeName
            val attrLen = `in`.nextInt
            match attrName:
            case tpnme.SignatureATTR:
                val sig = pool.getExternalName(`in`.nextChar)
                res.sig := sig.value
            case tpnme.SyntheticATTR: sym.setFlag(Flags.SyntheticArtifact)
            case tpnme.BridgeATTR: sym.setFlag(Flags.Bridge)
            case tpnme.DeprecatedATTR:
                val msg = Literal(Constant("see corresponding Javadoc for more information."))
                val since = Literal(Constant(""))
                res.annotations ::= Annotation.deferredSymAndTree(defn.DeprecatedAnnot):
                    New(defn.DeprecatedAnnot.typeRef, msg :: since :: Nil)
            case tpnme.ConstantValueATTR:
                val c = pool.getConstant(`in`.nextChar)
                if (c `ne` None): res.constant := c
                else:
                    report.warning(em"Invalid constant in attribute of {sym.showLocated} while parsing {classfile}")
            case tpnme.MethodParametersATTR:
                val paramCount = `in`.nextByte
                for i in 0 `until` paramCount:
                    val index = `in`.nextChar
                    val flags = `in`.nextChar
                    if index != 0:
                        val name = pool.getName(index)
                        if (flags & JAVA_ACC_SYNTHETIC) == 0: res.namedParams += (i, name.name)
            case tpnme.AnnotationDefaultATTR:
                sym.addAnnotation(Annotation(defn.AnnotationDefaultAnnot, Nil, sym.span))
                `in`.skip(attrLen)  # we don't actually parse the value
            # Java annotations on classes / methods / fields with RetentionPolicy.RUNTIME
            case tpnme.RuntimeVisibleAnnotationATTR | tpnme.RuntimeInvisibleAnnotationATTR:
                parseAnnotations(attrLen)
            # Java annotations on types, only needed to interpret nullness annotations right now
            case tpnme.RuntimeVisibleTypeAnnotationATTR | tpnme.RuntimeInvisibleTypeAnnotationATTR if ctx.explicitNulls:
                parseTypeAnnotations(attrLen)
            # TODO 1: parse runtime visible annotations on parameters
            # case tpnme.RuntimeParamAnnotationATTR

            # TODO 2: also parse RuntimeInvisibleParamAnnotation
            # i.e. java annotations with RetentionPolicy.CLASS?

            case tpnme.ExceptionsATTR: parseExceptions(attrLen)
            case tpnme.CodeATTR:
                `in`.skip(attrLen)
                # flag test will trigger completion and cycles, thus have to be lazy
                if (sym.owner.flagsUNSAFE.isAllOf(Flags.JavaInterface)):
                    sym.resetFlag(Flags.Deferred)
                    sym.owner.resetFlag(Flags.PureInterface)
                    report.log(s"{sym} in {sym.owner} is a java 8+ default method.")
            case tpnme.PermittedSubclassesATTR:
                sym.setFlag(Flags.Sealed)
                val numberOfClasses = `in`.nextChar
                for n in 0 `until` numberOfClasses:
                    val childName = pool.getClassName(`in`.nextChar.toInt)
                    res.permittedSubclasses ::= childName
            case tpnme.RecordATTR:
                # JVMS 4.7.30: each record component has a name, a descriptor, and attributes
                val components =
                    List.fill(`in`.nextChar):
                        val name = pool.getName(`in`.nextChar).value
                        val descriptor = pool.getExternalName(`in`.nextChar).value
                        skipAttributes()
                        (name, descriptor)

                val (names, descriptors) = components.unzip
                # JLS 8.10.4: the canonical constructor's descriptor is the concatenation of the component
                # descriptors, no other constructor can have that descriptor. It is vararg if the record is.
                val canonicalConstructor = descriptors.mkString("(", "", ")V")
                val isVararg = varargsConstructors.contains(canonicalConstructor)
                # Record the component names and whether it's vararg, see `Applications.javaRecordFields`
                res.annotations ::= Annotation.deferredSymAndTree(defn.JavaRecordFieldsAnnot):
                    JavaRecordFieldsAnnot.tpdTree(isVararg, names)
            case _: `in`.skip(attrLen)

        def parseExceptions(len: Int): Unit =
            """Parse the "Exceptions" attribute which denotes the exceptions
               thrown by a method.
            """
            val nClasses = `in`.nextChar
            for n in 0 `until` nClasses:
                # FIXME: this performs an equivalent of getExceptionTypes instead of getGenericExceptionTypes (SI-7065)
                val cls = pool.getClassName(`in`.nextChar.toInt)
                res.exceptions ::= cls

        def parseTypeAnnotations(len: Int): Unit =
            """ Parse the type annotations on the type of a field or method. They are only needed to
                interpret nullness annotations, so the ones on other types (e.g. type parameter bounds) are skipped.
            """
            val end = `in`.bp + len
            val nAnnots = `in`.nextChar
            var i := 0
            while i < nAnnots:
                val target = `in`.nextByte & 0xFF

                # Of the target info, we only need the index of an annotated parameter
                val paramIndex =
                    match (target: @switch):
                    case TA_FIELD | TA_METHOD_RETURN | TA_METHOD_RECEIVER: 0
                    case TA_METHOD_FORMAL_PARAMETER: `in`.nextByte & 0xFF
                    case TA_CLASS_TYPE_PARAMETER | TA_METHOD_TYPE_PARAMETER:
                        `in`.skip(1)
                        0
                    case TA_CLASS_EXTENDS | TA_CLASS_TYPE_PARAMETER_BOUND | TA_METHOD_TYPE_PARAMETER_BOUND | TA_THROWS:
                        `in`.skip(2)
                        0
                    case _: -1  # other targets are only found in the attributes of method bodies

                if paramIndex < 0:
                    `in`.bp := end
                    i := nAnnots
                else:
                    val path =
                        List.fill(`in`.nextByte & 0xFF):
                            val kind = `in`.nextByte & 0xFF
                            val argIndex = `in`.nextByte & 0xFF
                            (kind, argIndex)

                    val onMemberType =
                        target == TA_FIELD or target == TA_METHOD_RETURN or target == TA_METHOD_FORMAL_PARAMETER

                    match parseAnnotation(`in`.nextChar, skip = not onMemberType):
                    case Some(annot): res.typeAnnotations ::= TypeAnnotation(target, paramIndex, path, annot)
                    case `None`: ()
                    i += 1

        def parseAnnotations(len: Int): Unit =
            """ Parse a sequence of annotations and attaches them to the
                current symbol sym, except for the ScalaSignature annotation that it returns, if it is available.
            """
            val nAttr = `in`.nextChar
            for n in 0 `until` nAttr:
                match parseAnnotation(`in`.nextChar):
                case Some(annot): sym.addAnnotation(annot)
                case `None`: ()

        # begin parseAttributes
        for i in 0 `until` `in`.nextChar: parseAttribute()
        res

    def addAnnotationConstructor(classInfo: TempClassInfoType)(using Context): Unit =
        newSymbol(owner = classRoot.symbol, name = nme.CONSTRUCTOR, flags = Flags.Synthetic | Flags.JavaDefined | Flags.Method, info = new AnnotConstructorCompleter(classInfo)).entered
    """ Annotations in Scala are assumed to get all their arguments as constructor
        parameters. For Java annotations we need to fake it by making up the constructor.
    """

    class AnnotConstructorCompleter(classInfo: TempClassInfoType) extends LazyType:
        def complete(denot: SymDenotation)(using Context): Unit =
            val attrs =
                classInfo.decls.toList.filter: sym =>
                    sym.isTerm and sym != denot.symbol and sym.name != nme.CONSTRUCTOR

            val paramNames = attrs.map(_.name.asTermName)
            val paramTypes = attrs.map(_.info.resultType)
            denot.info := MethodType(paramNames, paramTypes, classRoot.typeRef)

    private def enterOwnInnerClasses()(using Context): Unit =
        """ Enter own inner classes in the right scope. It needs the scopes to be set up,
            and implicitly current class' superclasses.
        """
        def enterClassAndModule(entry: InnerClassEntry, file: AbstractFile, jflags: Int) =
            SymbolLoaders.enterClassAndModule(
                getOwner(jflags),
                entry.originalName,
                new ClassfileLoader(file),
                classTranslation.flags(jflags),
                getScope(jflags),
                getPrivateWithin(jflags)
            )

        for entry in innerClasses.valuesIterator:
            # create a new class member for immediate inner classes
            if entry.outer.name == currentClassName:
                match ctx.platform.classPath.findClassFile(entry.externalName):
                case Some(file): enterClassAndModule(entry, file, entry.jflags)
                case `None`: dependencyStub(getOwner(entry.jflags), entry).entered

    # Nothing$ and Null$ were incorrectly emitted with a Scala attribute
    # instead of ScalaSignature before 2.13.0-M2, see https://github.com/scala/scala/pull/5952
    private val scalaUnpickleAllowlist = List(tpnme.nothingClass, tpnme.nullClass)

    def unpickleOrParseInnerClasses()(using ctx: Context, `in`: DataReader): Option[Embedded] =
        """ Parse inner classes. Expects `in.bp` to point to the superclass entry.
            Restores the old `bp`.
            @return Some(unpickler) iff classfile is from Scala, so no Java info needs to be read.
        """
        val oldbp = `in`.bp
        try:
            skipSuperclasses()
            skipMembers()  # fields
            skipMembers()  # methods
            val attrs = `in`.nextChar
            val attrbp = `in`.bp

            def scan(target: TypeName): Boolean =
                `in`.bp := attrbp
                var i := 0
                while (i < attrs and pool.getName(`in`.nextChar).name.toTypeName != target):
                    val attrLen = `in`.nextInt
                    `in`.skip(attrLen)
                    i += 1
                i < attrs

            def unpickleScala(bytes: Array[Byte]): Some[Embedded] =
                val allowed = ctx.settings.Yscala2Unpickler.value

                def failUnless(cond: Boolean) =
                    assert(
                        cond,
                        s"Unpickling {classRoot.symbol.showLocated} from {classRoot.symbol.associatedFile} is not allowed with -Yscala2-unpickler {allowed}"
                    )

                if (allowed != "always"):
                    failUnless(allowed != "never")
                    val allowedList = allowed.split(java.io.File.pathSeparator).toList
                    val file = classRoot.symbol.associatedFile
                    # Using `.toString.contains` isn't great, but it's good enough for a debug flag.
                    failUnless(file == None or allowedList.exists(path => file.toString.contains(path)))
                val unpickler = new unpickleScala2.Scala2Unpickler(bytes, classRoot, moduleRoot)(ctx)
                withMode(Scala2UnpicklingMode)(unpickler.run())
                Some(unpickler)

            def parseScalaSigBytes: Array[Byte] =
                val tag = `in`.nextByte.toChar
                assert(tag == STRING_TAG, tag)
                pool.getBytes(`in`.nextChar)

            def parseScalaLongSigBytes: Array[Byte] =
                val tag = `in`.nextByte.toChar
                assert(tag == ARRAY_TAG, tag)
                val stringCount = `in`.nextChar

                val entries =
                    (0 `until` stringCount).traverse: i =>
                        yield:
                            val stag = `in`.nextByte.toChar
                            assert(stag == STRING_TAG, stag)
                            `in`.nextChar.toInt

                pool.getBytes(entries.toList)

            if (scan(tpnme.TASTYATTR)):
                val hint =
                    if classfile.resolveSibling(ClassPath.classNameToTasty(classfile.name)) != None:
                        "This is likely a bug in the compiler. Please report."
                    else: "This `.tasty` file is missing. Try cleaning the project to fix this issue."

                report.error(
                    s"Loading Scala 3 binary from {classfile}. It should have been loaded from `.tasty` file. {hint}",
                    NoSourcePosition
                )
                return `None`
            if scan(tpnme.ScalaATTR) and not scalaUnpickleAllowlist.contains(classRoot.name) and not (classRoot.name.startsWith("Tuple") and classRoot.name.endsWith("$sp")) and not (classRoot.name.startsWith("Product") and classRoot.name.endsWith("$sp")):
                # To understand the situation, it's helpful to know that:
                # - Scalac emits the `ScalaSig` attribute for classfiles with pickled information
                # and the `Scala` attribute for everything else.
                # - Dotty emits the `TASTY` attribute for classfiles with pickled information
                # and the `Scala` attribute for _every_ classfile.
                #
                # Therefore, if the `Scala` attribute is present but the `TASTY`
                # attribute isn't, this classfile is a compilation artifact.
                return Some(NoEmbedded)
            if (scan(tpnme.ScalaSignatureATTR)):
                if not scan(tpnme.RuntimeVisibleAnnotationATTR):
                    report.error:
                        em"No RuntimeVisibleAnnotations in classfile with ScalaSignature attribute: {classRoot.fullName}"
                    return `None`
                val attrLen = `in`.nextInt
                val nAnnots = `in`.nextChar
                var i := 0
                while (i < nAnnots):
                    val attrClass = pool.getType(`in`.nextChar).typeSymbol
                    val nArgs = `in`.nextChar
                    var j := 0
                    while (j < nArgs):
                        val argName = pool.getName(`in`.nextChar)
                        if (argName.name == nme.bytes):
                            if attrClass == defn.ScalaSignatureAnnot: return unpickleScala(parseScalaSigBytes)
                            else if attrClass == defn.ScalaLongSignatureAnnot: return unpickleScala(parseScalaLongSigBytes)
                        parseAnnotArg(skip = True)
                        j += 1
                    i += 1
            if (scan(tpnme.InnerClassesATTR)):
                val attrLen = `in`.nextInt
                val entries = `in`.nextChar.toInt
                for i in 0 `until` entries:
                    val innerIndex = `in`.nextChar
                    val outerIndex = `in`.nextChar
                    val nameIndex = `in`.nextChar
                    val jflags = `in`.nextChar
                    if (innerIndex != 0 and outerIndex != 0 and nameIndex != 0):
                        val inner = pool.getClassName(innerIndex)
                        val outer = pool.getClassName(outerIndex)
                        val name = pool.getName(nameIndex)
                        val entry = InnerClassEntry(inner, outer, name, jflags)
                        innerClasses(inner.value) := entry
            `None`
        finally: `in`.bp := oldbp

    case class InnerClassEntry(external: NameOrString, outer: NameOrString, name: NameOrString, jflags: Int):
        """ An entry in the InnerClasses attribute of this class file."""
        def externalName = external.value
        def outerName = outer.value
        def originalName = name.name
        # The name of the outer class, without its trailing $ if it has one.
        def strippedOuter = outer.name.stripModuleClassSuffix

    private def dependencyStub(owner: Symbol, entry: InnerClassEntry)(using Context): Symbol =
        newStubSymbol(owner, entry.originalName.toTypeName, CompilationUnitInfo(classfile))

    private object innerClasses:
        private val map = mutable.Map.empty[String, InnerClassEntry]
        def get(str: String): Option[InnerClassEntry] = map.get(str)
        def apply(str: String): InnerClassEntry = map(str)
        def update(str: String, entry: InnerClassEntry): Unit = map(str) := entry
        def valuesIterator: Iterator[InnerClassEntry] = map.valuesIterator

        def topLevelClass(name: String)(using Context): Symbol =
            """ Return the Symbol of the top level class enclosing `name`,
                or 'name's symbol if no entry found for `name`.
            """
            val tlName =
                if (map.contains(name)):
                    var entry := map(name)
                    while (map.contains(entry.outerName)): entry := map(entry.outerName)
                    entry.outerName
                else: name

            classNameToSymbol(tlName.toTypeName)

        def classSymbol(entry: InnerClassEntry)(using Context): Symbol =
            """ Return the class symbol for `entry`. It looks it up in its outer class.
                This might force outer class symbols.
            """
            def getMember(sym: Symbol, name: Name)(using Context): Symbol =
                if (isStatic(entry.jflags)):
                    if (sym == classRoot.symbol): staticScope.lookup(name)
                    else:
                        var moduleClass := sym.registeredCompanion
                        if (not moduleClass.exists and sym.isAbsent()): moduleClass := sym.scalacLinkedClass
                        moduleClass.info.member(name).symbol
                else if (sym == classRoot.symbol): instanceScope.lookup(name)
                else if (sym == classRoot.symbol.owner and name == classRoot.name): classRoot.symbol
                else: sym.info.member(name).symbol

            val outerName = entry.strippedOuter
            val innerName = entry.originalName
            val owner = classNameToSymbol(outerName)

            val result =
                match owner.denot.infoOrCompleter:
                case (_: StubInfo) if hasAnnotation(entry.jflags): requiredClass(innerName.toTypeName)
                # It's okay for the classfiles of Java annotations to be missing
                # from the classpath. If an annotation is defined as an inner class
                # we need to avoid forcing the outer class symbol here, and instead
                # return a new stub symbol for the inner class. This is tested by
                # `surviveMissingInnerClassAnnot` in AnnotationsTests.scala
                case _:
                    # This code gets called as part of initializing Definitions, when phases haven't been initialized yet
                    if typerPhase.period == Periods.Nowhere: getMember(owner, innerName.toTypeName)
                    else: atPhase(typerPhase)(getMember(owner, innerName.toTypeName))

            if result `eq` NoSymbol: dependencyStub(owner, entry) else: result

    def skipAttributes()(using `in`: DataReader): Unit =
        val attrCount = `in`.nextChar
        for i in 0 `until` attrCount:
            `in`.skip(2)
            `in`.skip(`in`.nextInt)

    def skipMembers()(using `in`: DataReader): Unit =
        val memberCount = `in`.nextChar
        for i in 0 `until` memberCount:
            `in`.skip(6)
            skipAttributes()

    def skipSuperclasses()(using `in`: DataReader): Unit =
        `in`.skip(2)  # superclass
        val ifaces = `in`.nextChar
        `in`.skip(2 * ifaces)

    #[protected]# def getOwner(flags: Int): Symbol =
        if (isStatic(flags)): moduleRoot.symbol else: classRoot.symbol

    #[protected]# def getScope(flags: Int): MutableScope =
        if (isStatic(flags)): staticScope else: instanceScope

    private def getPrivateWithin(jflags: Int)(using Context): Symbol =
        if ((jflags & (JAVA_ACC_PRIVATE | JAVA_ACC_PUBLIC)) == 0): classRoot.enclosingPackageClass
        else: NoSymbol

    private def isPrivate(flags: Int) = (flags & JAVA_ACC_PRIVATE) != 0
    private def isStatic(flags: Int) = (flags & JAVA_ACC_STATIC) != 0
    private def hasAnnotation(flags: Int) = (flags & JAVA_ACC_ANNOTATION) != 0

    class ConstantPool(using `in`: DataReader) extends AbstractConstantPool:
        def getClassSymbol(index: Int)(using ctx: Context, `in`: DataReader): Symbol =
            if (index <= 0 or len <= index): errorBadIndex(index)
            var c := values(index).asInstanceOf[Symbol]
            if (c `eq` None):
                val start = starts(index)
                if (`in`.getByte(start).toInt != CONSTANT_CLASS): errorBadTag(start)
                val name = getExternalName(`in`.getChar(start + 1))
                c := self[ClassfileParser].getClassSymbol(name.name)
                values(index) := c
            c

        def getClassOrArrayType(index: Int)(using ctx: Context, `in`: DataReader): Type =
            if (index <= 0 or len <= index): errorBadIndex(index)
            val value = values(index)
            if (value `eq` None):
                val start = starts(index)
                if (`in`.getByte(start).toInt != CONSTANT_CLASS): errorBadTag(start)
                val name = getExternalName(`in`.getChar(start + 1))
                if (name.value.charAt(0) == ARRAY_TAG):
                    val c = sigToType(name.value)
                    values(index) := c
                    c
                else:
                    val sym = classNameToSymbol(name.name)
                    values(index) := sym
                    sym.typeRef
            else:
                match value.runtimeChecked:
                case (tp: Type): tp
                case (cls: Symbol): cls.typeRef

        def getType(index: Int, isVarargs: Boolean = False)(using Context, DataReader): Type =
            sigToType(getExternalName(index).value, isVarargs = isVarargs)

    def getClassSymbol(name: SimpleName)(using Context): Symbol =
        if (name.endsWith("$") and (name `ne` nme.nothingRuntimeClass) and (name `ne` nme.nullRuntimeClass)):
            # Null$ and Nothing$ ARE classes
            requiredModule(name.dropRight(1))
        else: classNameToSymbol(name)
