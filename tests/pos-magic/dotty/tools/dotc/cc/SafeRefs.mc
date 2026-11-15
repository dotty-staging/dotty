# package dotty.tools
# package dotc
# package cc
from core import *
from Symbols import *
from Annotations import *
from util.Spans import NoSpan
from util import Property, SrcPos
from Contexts import Context, ctx, inContext
from Constants import Constant
from Decorators import *
from ast.tpd import *
from SymDenotations import *
from Flags import *
from Types import *
from Names import Name
from NameOps import isReplWrapperName
from config.Printers import capt

object SafeRefs:
    """ Check whether references from safe mode should be allowed"""
    val assumedSafePackages =
        List(
            "scala",
            "scala.runtime",
            "scala.collection.immutable",
            "scala.compiletime.ops",
            "scala.math",
            "scala.util",
            "scala.util.matching",
            "scala.caps",
            "java.math",
            "java.time",
            "java.util.function",
            "java.util.regex",
            "java.util.stream"
        )

    private def rejectSafe(sym: Symbol)(using Context): Unit =
        if not sym.infoOrCompleter.isInstanceOf[StubInfo]:
            inContext(ctx.withSource(sym.source)):
                sym.addAnnotation(Annotation(defn.RejectSafeAnnot, List(Literal(Constant(""))), NoSpan))
            if sym.`is`(ModuleVal): rejectSafe(sym.moduleClass)

    private def assumeSafe(sym: Symbol, `except`: List[String])(using Context): Unit =
        if not sym.infoOrCompleter.isInstanceOf[StubInfo]:
            val cls = if sym.`is`(ModuleVal): sym.moduleClass else: sym
            inContext(ctx.withSource(cls.source))(cls.addAnnotation(Annotation(defn.AssumeSafeAnnot, NoSpan)))
            for exc in `except`:
                for name in List(exc.toTermName, exc.toTypeName):
                    for mbr in cls.info.member(name).alternatives: rejectSafe(mbr.symbol)

    private def assumeSafe(name: String, `except`: List[String] = Nil)(using Context): Unit =
        assumeSafe(requiredClass(name), `except`)
        assumeSafe(requiredModule(name), `except`)

    private def rejectSafe(name: String)(using Context): Unit =
        rejectSafe(requiredClass(name))
        rejectSafe(requiredModule(name))

    def init()(using Context): Unit =
        """ Declare some classes and methods @assumeSafe or @rejectSafe. We can't (currently) put in
            annotations directly since some of these come from Java and others first need a bootstrapped
            compiler that updates Feature.ccException to allow experimental @assumeSafe and @rejectSafe.
            Once we have an updated ccException in the bootstrap compiler, we could add annotations
            to library classes manually, as long as these library classes are capture checked.
        """
        assumeSafe("scala.Predef", `except` = List("print", "println", "printf"))
        assumeSafe("scala.runtime.coverage.Invoker")
        assumeSafe("scala.reflect.ClassTag")
        assumeSafe("scala.util.Properties", `except` = List("setProp", "clearProp", "main"))
        assumeSafe("java.lang.Object")
        assumeSafe("java.lang.Boolean")
        assumeSafe("java.lang.Byte")
        assumeSafe("java.lang.Char")
        assumeSafe("java.lang.Character")
        assumeSafe("java.lang.Short")
        assumeSafe("java.lang.Integer")
        assumeSafe("java.lang.Long")
        assumeSafe("java.lang.Float")
        assumeSafe("java.lang.Double")
        assumeSafe("java.lang.Void")
        assumeSafe("java.lang.Enum")
        assumeSafe("java.lang.Math")
        assumeSafe("java.lang.StrictMath")
        assumeSafe("java.lang.Number")
        assumeSafe("java.lang.String")
        assumeSafe("java.lang.Throwable")
        assumeSafe("java.lang.Exception")
        assumeSafe("java.lang.RuntimeException")
        assumeSafe("java.lang.ArithmeticException")
        assumeSafe("java.lang.ArrayIndexOutOfBoundsException")
        assumeSafe("java.lang.ArrayStoreException")
        assumeSafe("java.lang.ClassCastException")
        assumeSafe("java.lang.ClassNotFoundException")
        assumeSafe("java.lang.CloneNotSupportedException")
        assumeSafe("java.lang.EnumConstantNotPresentException")
        assumeSafe("java.lang.IllegalAccessException")
        assumeSafe("java.lang.IllegalArgumentException")
        assumeSafe("java.lang.IllegalMonitorStateException")
        assumeSafe("java.lang.IllegalStateException")
        assumeSafe("java.lang.IllegalThreadStateException")
        assumeSafe("java.lang.IndexOutOfBoundsException")
        assumeSafe("java.lang.InstantiationException")
        assumeSafe("java.lang.InterruptedException")
        assumeSafe("java.lang.NegativeArraySizeException")
        assumeSafe("java.lang.NoSuchFieldException")
        assumeSafe("java.lang.NoSuchMethodException")
        assumeSafe("java.lang.NullPointerException")
        assumeSafe("java.lang.NumberFormatException")
        assumeSafe("java.lang.ReflectiveOperationException")
        assumeSafe("java.lang.SecurityException")
        assumeSafe("java.lang.StringIndexOutOfBoundsException")
        assumeSafe("java.lang.TypeNotPresentException")
        assumeSafe("java.lang.UnsupportedOperationException")
        # `java.lang.Error` and its subclasses are intentionally not marked safe:
        # they indicate serious VM-level problems and should not be caught or
        # thrown from safe code.
        assumeSafe("java.lang.StackTraceElement")
        assumeSafe("java.lang.Record")
        assumeSafe("java.lang.CharSequence")
        assumeSafe("java.lang.Comparable")
        assumeSafe(
            "java.lang.Class",
            `except` = List("accessFlags", "asSubclass", "cast", "describeConstable", "descriptorString", "desiredAssertionStatus", "forName", "forPrimitiveName", "getAnnotatedInterfaces", "getAnnotatedSuperclass", "getAnnotation", "getAnnotations", "getAnnotationsByType", "getCanonicalName", "getClasses", "getClassLoader", "getComponentType", "getConstructor", "getConstructors", "getDeclaredAnnotation", "getDeclaredAnnotations", "getDeclaredAnnotationsByType", "getDeclaredClasses", "getDeclaredConstructor", "getDeclaredConstructors", "getDeclaredField", "getDeclaredFields", "getDeclaredMethod", "getDeclaredMethods", "getDeclaringClass", "getEnclosingClass", "getEnclosingConstructor", "getEnclosingMethod", "getEnumConstants", "getField", "getFields", "getMethod", "getMethods", "getModifiers", "getModule", "getNestHost", "getNestMembers", "getPackage", "getPackageName", "getPermittedSubclasses", "getProtectionDomain", "getRecordComponents", "getResource", "getResourceAsStream", "getSigners", "getTypeParameters", "getTypeName", "newInstance", "cast", "toGenericString")
        )
        assumeSafe("java.util.Locale", `except` = List("setDefault"))
        assumeSafe("java.util.TimeZone", `except` = List("setDefault", "setID", "setRawOffset"))
        assumeSafe("java.util.UUID", `except` = List("randomUUID"))
        assumeSafe("java.util.Objects")
        assumeSafe("java.util.Optional")
        assumeSafe("java.util.OptionalInt")
        assumeSafe("java.util.OptionalLong")
        assumeSafe("java.util.OptionalDouble")
        assumeSafe("java.util.NoSuchElementException")
        rejectSafe("scala.Console")
        rejectSafe("scala.unchecked")
        rejectSafe("scala.annotation.unchecked.uncheckedOverride")
        rejectSafe("scala.annotation.unchecked.uncheckedStable")
        rejectSafe("scala.annotation.unchecked.uncheckedVariance")
        rejectSafe("scala.annotation.unchecked.uncheckedCaptures")
        rejectSafe("scala.util.DynamicVariable")
        rejectSafe("scala.util.Using")  # todo capture check Using
        # Reject mutable classes in scala.runtime
        rejectSafe("scala.runtime.BooleanRef")
        rejectSafe("scala.runtime.ByteRef")
        rejectSafe("scala.runtime.CharRef")
        rejectSafe("scala.runtime.DoubleRef")
        rejectSafe("scala.runtime.FloatRef")
        rejectSafe("scala.runtime.IntRef")
        rejectSafe("scala.runtime.LongRef")
        rejectSafe("scala.runtime.ShortRef")
        rejectSafe("scala.runtime.ObjectRef")
        rejectSafe("scala.runtime.VolatileBooleanRef")
        rejectSafe("scala.runtime.VolatileByteRef")
        rejectSafe("scala.runtime.VolatileCharRef")
        rejectSafe("scala.runtime.VolatileDoubleRef")
        rejectSafe("scala.runtime.VolatileFloatRef")
        rejectSafe("scala.runtime.VolatileIntRef")
        rejectSafe("scala.runtime.VolatileLongRef")
        rejectSafe("scala.runtime.VolatileShortRef")
        rejectSafe("scala.runtime.VolatileObjectRef")
        rejectSafe("scala.runtime.LazyRef")
        rejectSafe("scala.runtime.LazyBoolean")
        rejectSafe("scala.runtime.LazyByte")
        rejectSafe("scala.runtime.LazyChar")
        rejectSafe("scala.runtime.LazyShort")
        rejectSafe("scala.runtime.LazyInt")
        rejectSafe("scala.runtime.LazyLong")
        rejectSafe("scala.runtime.LazyFloat")
        rejectSafe("scala.runtime.LazyDouble")
        rejectSafe("scala.runtime.LazyUnit")

    def allowDollarIn(name: Name)(using Context): Boolean =
        name.isReplWrapperName and ctx.mode.`is`(Mode.Interactive)
    """ Allow name in safe mode even though it contains `$` characters"""

    private def fail(sym: Symbol, reason: String, pos: SrcPos)(using Context) =
        report.error(
            em"Cannot refer to {sym.sanitizedDescription}{sym.showExtendedLocation} from safe code since {reason}",
            pos
        )
        False

    private def checkNotRejected(sym: Symbol, pos: SrcPos)(using Context): Boolean =
        not sym.exists or sym.`is`(Package) or sym.getAnnotation(defn.RejectSafeAnnot).matchWith:
            case Some(annot):
                val message = annot.argumentConstantString(0).getOrElse("")
                fail(sym, if message.nonEmpty: message else: i"it is tagged @rejectSafe", pos)
            case _: checkNotRejected(sym.owner, pos)

    object checker extends TreeTraverser:
        """ Check that all nodes of given tree for the following conditions.
             - No reference to a symbol under a @rejectSafe annotation
             - All references to static symbols are assumed safe: This means
               they have been compiled in safe mode, or have an @assumeSafe
               annotation or are owned by a symbol with an @assumeSafe annotation.
             - No reference to a user-defined annotation which is marked @rejectSafe
        """
        private var checkTypes := False

        def traverse(tree: Tree)(using Context) =
            val sym = tree.symbol
            match tree:
            case (tree: Ident):
                checkNotRejected(sym, tree.srcPos)

                val isStatic =
                    match tree.tpe:
                    case NamedType(prefix, _):
                        match prefix.dealias:
                        case (prefix: ThisType): prefix.cls.isStatic
                        case (prefix: TermRef): prefix.symbol.isStatic
                        case _: sym.isStatic
                    case _: sym.isStatic

                # if sym is not static it is local, a parameter, or comes from another symbol,
                # which has been checked
                if isStatic and (checkTypes or sym.isTerm): checkSafe(sym, tree)
            case (tree: Select):
                checkNotRejected(sym, tree.srcPos)
                if sym.isStatic and (checkTypes or sym.isTerm): checkSafe(sym, tree) else: traverseChildren(tree)
            case New(tpt):
                val saved = checkTypes
                checkTypes := True
                try: traverse(tpt)
                finally: checkTypes := saved
            case Inlined(call, _, _): traverse(call)
            case (tree: MemberDef) if not sym.`is`(Synthetic):
                for ann in sym.annotations: checkSafeAnnot(ann, sym.srcPos)
                traverseChildren(tree)
            case (tree: TypeApply) if sym == defn.Any_asInstanceOf:
                report.error(em"Cannot use asInstanceOf in safe mode", tree.srcPos)
            case Annotated(arg, annot):
                checkNotRejected(annot.symbol, annot.srcPos.orElse(tree.srcPos))
                traverseChildren(arg)
            case (tree: Import): ()
            # skip imports, we want to be able to wildcard import from an unsafe
            # object as long as all used members are @assumeSafe
            case _: traverseChildren(tree)

    def checkSafe(sym: Symbol, tree: Tree)(using Context): Unit =
        def isSafe(sym: Symbol): Boolean =
            if not sym.exists: False
            else if sym.`is`(Package): defn.assumedSafePackages.contains(sym)
            else:
                sym.hasAnnotation(defn.AssumeSafeAnnot)
                or isSafe(if sym.`is`(ModuleVal): sym.moduleClass else: sym.owner)

        if sym.exists and not sym.`is`(Package) and not isSafe(sym):
            fail(sym, "it is neither compiled in safe mode nor tagged with @assumedSafe", tree.srcPos)
        else: capt.println(i"checked safe {tree}, {sym}")

    private def checkSafeAnnot(ann: Annotation, pos: SrcPos)(using Context): Unit =
        val span = ann.tree.span
        # Skip compiler inserted annotations that have no or zero extent span.
        if not span.exists or span.isZeroExtent: return
        checkNotRejected(ann.symbol, ann.tree.srcPos)
