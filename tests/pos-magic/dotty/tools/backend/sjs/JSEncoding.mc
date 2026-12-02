# package dotty.tools.backend.sjs
from scala.collection import mutable
from .dotty.tools.dotc.core import *
from .Contexts import *
from .Flags import *
from .Types import *
from .Symbols import *
from .NameOps import *
from .Names import *
from .StdNames import *
from .dotty.tools.dotc.transform.sjs.JSSymUtils import *
from .dotty.tools.sjs import ir
from .dotty.tools.sjs.ir import Trees as js, Types as jstpe, WellKnownNames as jswkn
from .dotty.tools.sjs.ir.Names import LocalName, LabelName, SimpleFieldName, FieldName, SimpleMethodName, MethodName, ClassName
from .dotty.tools.sjs.ir import OriginalName
from .dotty.tools.sjs.ir.OriginalName import NoOriginalName
from .dotty.tools.sjs.ir import UTF8String
from .JSDefinitions import jsdefn

object JSEncoding:
    """ Encoding of symbol names for JavaScript

        Some issues that this encoding solves:
        * Overloading: encode the full signature in the JS name
        * Same scope for fields and methods of a class
        * Global access to classes and modules (by their full name)

        @author Sébastien Doeraene
    """
    val JSSuperClassParamName = LocalName("superClass$")
    """ Name of the capture param storing the JS super class.

        This is used by the dispatchers of exposed JS methods and properties of
        nested JS classes when they need to perform a super call. Other super
        calls (in the actual bodies of the methods, not in the dispatchers) do
        not use this value, since they are implemented as static methods that do
        not have access to it. Instead, they get the JS super class value through
        the magic method inserted by `ExplicitLocalJS`, leveraging `lambdalift`
        to ensure that it is properly captured.

        Using this identifier is only allowed if it was reserved in the current
        local name scope using `reserveLocalName`. Otherwise, this name can
        clash with another local identifier.
    """

    private val ScalaRuntimeNothingClassName = ClassName("scala.runtime.Nothing$")
    private val ScalaRuntimeNullClassName = ClassName("scala.runtime.Null$")
    private val dynamicImportForwarderSimpleName = SimpleMethodName("dynamicImport$")

    # Fresh local name generator ----------------------------------------------

    open class LocalNameGenerator:
        from .LocalNameGenerator import *
        private val usedLocalNames = mutable.Set.empty[LocalName]
        private val localSymbolNames = mutable.Map.empty[Symbol, LocalName]
        private val usedLabelNames = mutable.Set.empty[LabelName]
        private val labelSymbolNames = mutable.Map.empty[Symbol, LabelName]
        private var returnLabelName: Option[LabelName] := `None`

        open def reserveLocalName(name: LocalName): Unit =
            require(
                usedLocalNames.isEmpty,
                s"Trying to reserve the name '{name}' but names have already been allocated"
            )
            usedLocalNames += name

        private def freshNameGeneric[N <: ir.Names.Name](base: N, usedNamesSet: mutable.Set[N])(withSuffix: (N, String) => N): N =
            var suffix := 1
            var result := base
            while (usedNamesSet(result)):
                suffix += 1
                result := withSuffix(base, "$" + suffix)
            usedNamesSet += result
            result

        open def freshName(base: LocalName): LocalName =
            freshNameGeneric(base, usedLocalNames)(_.withSuffix(_))

        open def freshName(base: String): LocalName = freshName(LocalName(base))

        open def freshLocalIdent()(using pos: ir.Position): js.LocalIdent =
            js.LocalIdent(freshName(xLocalName))

        open def freshLocalIdent(base: LocalName)(using pos: ir.Position): js.LocalIdent =
            js.LocalIdent(freshName(base))

        open def freshLocalIdent(base: String)(using pos: ir.Position): js.LocalIdent =
            freshLocalIdent(LocalName(base))

        open def freshLocalIdent(base: TermName)(using pos: ir.Position): js.LocalIdent =
            freshLocalIdent(base.mangledString)

        open def localSymbolName(sym: Symbol)(using Context): LocalName =
            localSymbolNames.getOrElseUpdate(sym, local:
                #[ The emitter does not like local variables that start with a '$',
                 * because it needs to encode them not to clash with emitter-generated
                 * names. There are two common cases, caused by scalac-generated names:
                 * - the `$this` parameter of tailrec methods and "extension" methods of
                 *   AnyVals, which scalac knows as `nme.SELF`, and
                 * - the `$outer` parameter of inner class constructors, which scalac
                 *   knows as `nme.OUTER`.
                 * We choose different base names for those two cases instead, so that
                 * the avoidance mechanism of the emitter doesn't happen as a common
                 * case. It can still happen for user-defined variables, but in that case
                 * the emitter will deal with it.
                ]#
                base =
                    match sym.name:
                    case nme.SELF: "this$"  # instead of $this
                    case nme.OUTER: "outer"  # instead of $outer
                    case name: name.mangledString

                freshName(base)
            )

        open def freshLabelName(base: LabelName): LabelName =
            freshNameGeneric(base, usedLabelNames)(_.withSuffix(_))

        open def freshLabelName(base: String): LabelName = freshLabelName(LabelName(base))

        open def labelSymbolName(sym: Symbol)(using Context): LabelName =
            labelSymbolNames.getOrElseUpdate(sym, freshLabelName(sym.javaSimpleName))

        open def getEnclosingReturnLabel(): LabelName =
            if (returnLabelName.isEmpty): returnLabelName := Some(freshLabelName("_return"))
            returnLabelName.get

        #[ If this `LocalNameGenerator` has a `returnLabelName` (often added in the
         * construction of the `body` argument), wrap the resulting js.Tree to use that label.
        ]#
        open def makeLabeledIfRequiresEnclosingReturn(tpe: jstpe.Type)(body: js.Tree)(using pos: ir.Position): js.Tree =
            match returnLabelName:
            case `None`: body
            case Some(labelName): js.Labeled(labelName, tpe, body)

    private object LocalNameGenerator:
        private val xLocalName = LocalName("x")

    # Encoding methods ----------------------------------------------------------

    def encodeLabelSym(sym: Symbol)(using ctx: Context, localNames: LocalNameGenerator): LabelName =
        require(sym.`is`(Flags.Label), "encodeLabelSym called with non-label symbol: " + sym)
        localNames.labelSymbolName(sym)

    def encodeFieldSym(sym: Symbol)(using ctx: Context, pos: ir.Position): js.FieldIdent =
        js.FieldIdent(FieldName(encodeClassName(sym.owner), SimpleFieldName(encodeFieldSymAsString(sym))))

    def anonJSClassFieldIdentToStringLiteral(ident: js.FieldIdent): js.StringLiteral =
        """ Turns a FieldIdent for a private field an anon JS class into a string literal.

            Since we only do that for anon JS classes, which cannot be extended, we
            can ignore the `className` qualifier of the field ident.
        """
        js.StringLiteral(ident.name.simpleName.nameString)(using ident.pos)

    def encodeAnonJSClassFieldSymAsStringLiteral(sym: Symbol)(using ctx: Context, pos: ir.Position): js.StringLiteral =
        """ Shortcut for `anonJSClassFieldIdentToStringLiteral(encodeFieldSym(sym))`."""
        js.StringLiteral(encodeFieldSymAsString(sym))

    private def encodeFieldSymAsString(sym: Symbol)(using Context): String =
        require(
            sym.owner.isClass and sym.isTerm and not sym.isOneOf(MethodOrModule),
            "encodeFieldSym called with non-field symbol: " + sym
        )
        name0 = sym.javaSimpleName
        if (name0.charAt(name0.length() - 1) != c' '): name0 else: name0.substring(0, name0.length() - 1)

    def encodeMethodSym(sym: Symbol, reflProxy: Boolean = False)(using ctx: Context, pos: ir.Position): js.MethodIdent =
        require(sym.`is`(Flags.Method), "encodeMethodSym called with non-method symbol: " + sym)
        tpe = sym.info
        paramTypeRefs0 = tpe.firstParamTypes.map(paramOrResultTypeRef(_))
        hasExplicitThisParameter = not sym.`is`(JavaStatic) and sym.owner.isNonNativeJSClass

        paramTypeRefs =
            if (not hasExplicitThisParameter): paramTypeRefs0 else: encodeClassRef(sym.owner) :: paramTypeRefs0

        name = sym.name
        simpleName = SimpleMethodName(name.mangledString)

        methodName =
            if (sym.isClassConstructor): MethodName.constructor(paramTypeRefs)
            else if (reflProxy): MethodName.reflectiveProxy(simpleName, paramTypeRefs)
            else: MethodName(simpleName, paramTypeRefs, paramOrResultTypeRef(patchedResultType(sym)))

        js.MethodIdent(methodName)

    def encodeJSNativeMemberSym(sym: Symbol)(using Context, ir.Position): js.MethodIdent =
        require(
            sym.hasAnnotation(jsdefn.JSNativeAnnot),
            "encodeJSNativeMemberSym called with non-native symbol: " + sym
        )
        if (sym.`is`(Method)): encodeMethodSym(sym) else: encodeFieldSymAsMethod(sym)

    def encodeStaticMemberSym(sym: Symbol)(using Context, ir.Position): js.MethodIdent =
        require(
            sym.`is`(Flags.JavaStaticTerm),
            "encodeStaticMemberSym called with non-static symbol: " + sym
        )
        encodeFieldSymAsMethod(sym)

    private def encodeFieldSymAsMethod(sym: Symbol)(using Context, ir.Position): js.MethodIdent =
        name = sym.name
        resultTypeRef = paramOrResultTypeRef(sym.info)
        methodName = MethodName(name.mangledString, Nil, resultTypeRef)
        js.MethodIdent(methodName)

    def encodeDynamicImportForwarderIdent(params: List[Symbol])(using Context, ir.Position): js.MethodIdent =
        paramTypeRefs = params.map(sym => paramOrResultTypeRef(sym.info))
        resultTypeRef = jstpe.ClassRef(jswkn.ObjectClass)
        methodName = MethodName(dynamicImportForwarderSimpleName, paramTypeRefs, resultTypeRef)
        js.MethodIdent(methodName)

    private def paramOrResultTypeRef(tpe: Type)(using Context): jstpe.TypeRef =
        """ Computes the type ref for a type, to be used in a method signature."""
        toParamOrResultTypeRef(toTypeRef(tpe))

    def encodeLocalSym(sym: Symbol)(using Context, ir.Position, LocalNameGenerator): js.LocalIdent =
        js.LocalIdent(encodeLocalSymName(sym))

    def encodeLocalSymName(sym: Symbol)(using ctx: Context, localNames: LocalNameGenerator): LocalName =
        require(
            not sym.owner.isClass and sym.isTerm and not sym.`is`(Flags.Method) and not sym.`is`(Flags.Module),
            "encodeLocalSym called with non-local symbol: " + sym
        )
        localNames.localSymbolName(sym)

    def encodeClassType(sym: Symbol)(using Context): jstpe.Type =
        if (sym == defn.ObjectClass): jstpe.AnyType
        else if (sym.isJSType): jstpe.AnyType
        else:
            assert(sym != defn.ArrayClass, "encodeClassType() cannot be called with ArrayClass")
            jstpe.ClassType(encodeClassName(sym), nullable = True, exact = False)

    def encodeClassRef(sym: Symbol)(using Context): jstpe.ClassRef =
        jstpe.ClassRef(encodeClassName(sym))

    def encodeClassNameIdent(sym: Symbol)(using ctx: Context, pos: ir.Position): js.ClassIdent =
        js.ClassIdent(encodeClassName(sym))

    def encodeClassName(sym: Symbol)(using Context): ClassName =
        sym1 = if (sym.isAllOf(ModuleClass | JavaDefined)): sym.linkedClass else: sym
        #[ Some rewirings:
         * - scala.runtime.BoxedUnit to java.lang.Void, as the IR expects.
         *   BoxedUnit$ is a JVM artifact.
         * - scala.Nothing to scala.runtime.Nothing$.
         * - scala.Null to scala.runtime.Null$.
        ]#
        if (sym1 == defn.BoxedUnitClass): jswkn.BoxedUnitClass
        else if (sym1 == defn.NothingClass): ScalaRuntimeNothingClassName
        else if (sym1 == defn.NullClass): ScalaRuntimeNullClassName
        else: ClassName(sym1.javaClassName)

    def toParamOrResultTypeRef(typeRef: jstpe.TypeRef): jstpe.TypeRef =
        """ Converts a general TypeRef to a TypeRef to be used in a method signature."""
        match typeRef:
        case jstpe.ClassRef(ScalaRuntimeNullClassName): jstpe.NullRef
        case jstpe.ClassRef(ScalaRuntimeNothingClassName): jstpe.NothingRef
        case _: typeRef

    def toIRTypeAndTypeRef(tp: Type)(using Context): (jstpe.Type, jstpe.TypeRef) =
        typeRefInternal = toTypeRefInternal(tp)
        (toIRTypeInternal(typeRefInternal), typeRefInternal._1)

    def toIRType(tp: Type)(using Context): jstpe.Type = toIRTypeInternal(toTypeRefInternal(tp))

    private def toIRTypeInternal(typeRefInternal: (jstpe.TypeRef, Symbol))(using Context): jstpe.Type =
        match typeRefInternal._1:
        case jstpe.PrimRef(irTpe): irTpe
        case (typeRef: jstpe.ClassRef):
            sym = typeRefInternal._2
            if (sym == defn.ObjectClass or sym.isJSType): jstpe.AnyType
            else if (sym == defn.NothingClass): jstpe.NothingType
            else if (sym == defn.NullClass): jstpe.NullType
            else: jstpe.ClassType(typeRef.className, nullable = True, exact = False)
        case (typeRef: jstpe.ArrayTypeRef): jstpe.ArrayType(typeRef, nullable = True, exact = False)
        case (typeRef: jstpe.TransientTypeRef):
            raise AssertionError(s"Unexpected transient type ref {typeRef} for {typeRefInternal._2}")

    def toTypeRef(tp: Type)(using Context): jstpe.TypeRef = toTypeRefInternal(tp)._1

    private def toTypeRefInternal(tp: Type)(using Context): (jstpe.TypeRef, Symbol) =
        def primitiveOrClassToTypeRef(sym: Symbol): (jstpe.TypeRef, Symbol) =
            assert(sym.isClass, sym)

            #assert(sym != defn.ArrayClass || isCompilingArray, sym)
            typeRef =
                if (sym.isPrimitiveValueClass):
                    if (sym == defn.UnitClass): jstpe.VoidRef
                    else if (sym == defn.BooleanClass): jstpe.BooleanRef
                    else if (sym == defn.CharClass): jstpe.CharRef
                    else if (sym == defn.ByteClass): jstpe.ByteRef
                    else if (sym == defn.ShortClass): jstpe.ShortRef
                    else if (sym == defn.IntClass): jstpe.IntRef
                    else if (sym == defn.LongClass): jstpe.LongRef
                    else if (sym == defn.FloatClass): jstpe.FloatRef
                    else if (sym == defn.DoubleClass): jstpe.DoubleRef
                    else: raise new Exception(s"unknown primitive value class {sym}")
                else: encodeClassRef(sym)

            (typeRef, sym)

        def nonClassTypeRefToTypeRef(sym: Symbol): (jstpe.TypeRef, Symbol) =
            """When compiling Array.scala, the type parameter T is not erased and shows up in method
               signatures, e.g. `def apply(i: Int): T`. A TyperRef to T is replaced by ObjectReference.
            """
            #assert(sym.isType && isCompilingArray, sym)
            (jstpe.ClassRef(jswkn.ObjectClass), defn.ObjectClass)

        match tp.widenDealias:
        # Array type such as Array[Int] (kept by erasure)
        case JavaArrayType(el):
            elTypeRef = toTypeRefInternal(el)
            (jstpe.ArrayTypeRef.of(elTypeRef._1), elTypeRef._2)
        case (t: TypeRef):  # See comment on nonClassTypeRefToBType
            if (not t.symbol.isClass): nonClassTypeRefToTypeRef(t.symbol)
            else: primitiveOrClassToTypeRef(t.symbol)
        # Common reference to a type such as scala.Int or java.lang.String
        case Types.ClassInfo(_, sym, _, _, _):
            #[ We get here, for example, for genLoadModule, which invokes
             * toTypeKind(moduleClassSymbol.info)
            ]#
            primitiveOrClassToTypeRef(sym)
        #[ AnnotatedType should (probably) be eliminated by erasure. However we know it happens for
         * meta-annotated annotations (@(ann @getter) val x = 0), so we don't emit a warning.
         * The type in the AnnotationInfo is an AnnotatedTpe. Tested in jvm/annotations.scala.
        ]#
        case AnnotatedType(t, _) as a:
            #debuglog(s"typeKind of annotated type $a")
            toTypeRefInternal(t)

    def patchedResultType(sym: Symbol)(using Context): Type =
        """ Patches the result type of a method symbol to sanitize it.

            For some reason, dotc thinks that the `info.resultType`of an
            `isConstructor` method (for classes or traits) is the enclosing class
            or trait, but the bodies and usages act as if the result type was `Unit`.

            This method returns `UnitType` for constructor methods, and otherwise
            `sym.info.resultType`.
        """
        if (sym.isConstructor): defn.UnitType else: sym.info.resultType

    def originalNameOfLocal(sym: Symbol)(using ctx: Context, localNames: LocalNameGenerator): OriginalName =
        irName = localNames.localSymbolName(sym)
        originalName = UTF8String(sym.name.unexpandedName.toString)
        if (UTF8String.equals(originalName, irName.encoded)): NoOriginalName
        else: OriginalName(originalName)

    def originalNameOfField(sym: Symbol)(using Context): OriginalName = originalNameOf(sym.name)
    def originalNameOfMethod(sym: Symbol)(using Context): OriginalName = originalNameOf(sym.name)
    def originalNameOfClass(sym: Symbol)(using Context): OriginalName = originalNameOf(sym.fullName)

    private def originalNameOf(name: Name): OriginalName =
        originalName = name.unexpandedName.toString
        if (originalName == name.mangledString): NoOriginalName else: OriginalName(originalName)
