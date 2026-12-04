# package dotty.tools.backend.sjs
from .dotty.tools.dotc.core import *
from .Names import TermName
from .Types import *
from .Contexts import *
from .Symbols import *
from .Decorators import em
from .dotty.tools.backend import ScalaPrimitives
from .dotty.tools.dotc.ast.tpd import *
from .dotty.tools.dotc import report
from .dotty.tools.dotc.util import ReadOnlyMap
from scala.annotation import constructorOnly

object JSPrimitives:
    inline val FirstJSPrimitiveCode = 300
    inline val DYNNEW = FirstJSPrimitiveCode + 1  # Instantiate a new JavaScript object
    inline val ARR_CREATE = DYNNEW + 1  # js.Array.apply (array literal syntax)
    inline val TYPEOF = ARR_CREATE + 1  # typeof x
    inline val JS_NATIVE = TYPEOF + 1  # js.native. Marker method. Fails if tried to be emitted.
    inline val UNITVAL = JS_NATIVE + 1  # () value, which is undefined
    inline val JS_NEW_TARGET = UNITVAL + 1  # js.new.target
    inline val JS_IMPORT = JS_NEW_TARGET + 1  # js.import.apply(specifier)
    inline val JS_IMPORT_META = JS_IMPORT + 1  # js.import.meta
    inline val JS_ASYNC = JS_IMPORT_META + 1  # js.async
    inline val JS_AWAIT = JS_ASYNC + 1  # js.await
    inline val CONSTRUCTOROF = JS_AWAIT + 1  # runtime.constructorOf(clazz)
    inline val CREATE_INNER_JS_CLASS = CONSTRUCTOROF + 1  # runtime.createInnerJSClass
    inline val CREATE_LOCAL_JS_CLASS = CREATE_INNER_JS_CLASS + 1  # runtime.createLocalJSClass
    inline val WITH_CONTEXTUAL_JS_CLASS_VALUE = CREATE_LOCAL_JS_CLASS + 1  # runtime.withContextualJSClassValue
    inline val DYNAMIC_IMPORT = WITH_CONTEXTUAL_JS_CLASS_VALUE + 1  # runtime.dynamicImport
    inline val STRICT_EQ = DYNAMIC_IMPORT + 1  # js.special.strictEquals
    inline val IN = STRICT_EQ + 1  # js.special.in
    inline val INSTANCEOF = IN + 1  # js.special.instanceof
    inline val DELETE = INSTANCEOF + 1  # js.special.delete
    inline val FORIN = DELETE + 1  # js.special.forin
    inline val JS_THROW = FORIN + 1  # js.special.throw
    inline val JS_TRY_CATCH = JS_THROW + 1  # js.special.tryCatch
    inline val WRAP_AS_THROWABLE = JS_TRY_CATCH + 1  # js.special.wrapAsThrowable
    inline val UNWRAP_FROM_THROWABLE = WRAP_AS_THROWABLE + 1  # js.special.unwrapFromThrowable
    inline val DEBUGGER = UNWRAP_FROM_THROWABLE + 1  # js.special.debugger
    inline val LINKTIME_IF = DEBUGGER + 1  # LinkingInfo.linkTimeIf
    inline val THROW = LINKTIME_IF + 1  # <special-ops>.throw
    inline val NEW_ARRAY = THROW + 1  # scala.runtime.Arrays.newArray
    inline val UNION_FROM = NEW_ARRAY + 1  # js.|.from
    inline val UNION_FROM_TYPE_CONSTRUCTOR = UNION_FROM + 1  # js.|.fromTypeConstructor
    inline val REFLECT_SELECTABLE_SELECTDYN = UNION_FROM_TYPE_CONSTRUCTOR + 1  # scala.reflect.Selectable.selectDynamic
    inline val REFLECT_SELECTABLE_APPLYDYN = REFLECT_SELECTABLE_SELECTDYN + 1  # scala.reflect.Selectable.applyDynamic
    inline val LastJSPrimitiveCode = REFLECT_SELECTABLE_APPLYDYN
    def isJSPrimitive(code: Int): Boolean = code >= FirstJSPrimitiveCode and code <= LastJSPrimitiveCode

open class JSPrimitives()(using @constructorOnly initCtx: Context) extends ScalaPrimitives:
    from .JSPrimitives import *
    private val jsPrimitives: ReadOnlyMap[Symbol, Int] = initJSPrimitives

    override open def getPrimitive(sym: Symbol)(using Context): Option[Int] =
        jsPrimitives.get(sym).orElse(super.getPrimitive(sym))

    private def initJSPrimitives(using Context): ReadOnlyMap[Symbol, Int] =
        """ Initialize the primitive map"""
        primitives = MutableSymbolMap[Int]()

        # !!! Code duplicate with ScalaPrimitives

        def addPrimitive(s: Symbol, code: Int): Unit =
            """ Add a primitive operation to the map"""
            assert(not primitives.contains(s), "Duplicate primitive " + s)
            primitives(s) := code

        def addPrimitives(cls: Symbol, method: TermName, code: Int)(using Context): Unit =
            alts = cls.info.member(method).alternatives.map(_.symbol)
            if (alts.isEmpty): report.error(em"Unknown primitive method {cls}.{method}")
            else: for s in alts: addPrimitive(s, code)

        jsdefn = JSDefinitions.jsdefn
        addPrimitive(jsdefn.JSDynamic_newInstance, DYNNEW)
        addPrimitive(jsdefn.JSArray_apply, ARR_CREATE)
        addPrimitive(jsdefn.JSPackage_typeOf, TYPEOF)
        addPrimitive(jsdefn.JSPackage_native, JS_NATIVE)
        addPrimitive(jsdefn.JSPackage_async, JS_ASYNC)
        addPrimitive(jsdefn.JSPackage_await, JS_AWAIT)
        addPrimitive(defn.BoxedUnit_UNIT, UNITVAL)
        addPrimitive(jsdefn.JSNew_target, JS_NEW_TARGET)
        addPrimitive(jsdefn.JSImport_apply, JS_IMPORT)
        addPrimitive(jsdefn.JSImport_meta, JS_IMPORT_META)
        addPrimitive(jsdefn.Runtime_constructorOf, CONSTRUCTOROF)
        addPrimitive(jsdefn.Runtime_createInnerJSClass, CREATE_INNER_JS_CLASS)
        addPrimitive(jsdefn.Runtime_createLocalJSClass, CREATE_LOCAL_JS_CLASS)
        addPrimitive(jsdefn.Runtime_withContextualJSClassValue, WITH_CONTEXTUAL_JS_CLASS_VALUE)
        addPrimitive(jsdefn.Runtime_dynamicImport, DYNAMIC_IMPORT)
        addPrimitive(jsdefn.Special_strictEquals, STRICT_EQ)
        addPrimitive(jsdefn.Special_in, IN)
        addPrimitive(jsdefn.Special_instanceof, INSTANCEOF)
        addPrimitive(jsdefn.Special_delete, DELETE)
        addPrimitive(jsdefn.Special_forin, FORIN)
        addPrimitive(jsdefn.Special_throw, JS_THROW)
        addPrimitive(jsdefn.Special_tryCatch, JS_TRY_CATCH)
        addPrimitive(jsdefn.Special_wrapAsThrowable, WRAP_AS_THROWABLE)
        addPrimitive(jsdefn.Special_unwrapFromThrowable, UNWRAP_FROM_THROWABLE)
        addPrimitive(jsdefn.Special_debugger, DEBUGGER)
        addPrimitive(jsdefn.LinkingInfo_linkTimeIf, LINKTIME_IF)
        addPrimitive(defn.throwMethod, THROW)
        addPrimitive(defn.newArrayMethod, NEW_ARRAY)
        addPrimitive(jsdefn.PseudoUnion_from, UNION_FROM)
        addPrimitive(jsdefn.PseudoUnion_fromTypeConstructor, UNION_FROM_TYPE_CONSTRUCTOR)
        addPrimitive(jsdefn.ReflectSelectable_selectDynamic, REFLECT_SELECTABLE_SELECTDYN)
        addPrimitive(jsdefn.ReflectSelectable_applyDynamic, REFLECT_SELECTABLE_APPLYDYN)
        primitives
