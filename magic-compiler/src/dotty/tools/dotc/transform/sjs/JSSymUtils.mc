# package dotty.tools.dotc
# package transform
# package sjs
from .core import *
from .Constants import *
from .Contexts import *
from .Flags import *
from .NameOps import *
from .Names import *
from .Phases import *
from .StdNames import *
from .Symbols import *
from .ast.Trees import *
from .Types import *
from .dotty.tools.backend.sjs.JSDefinitions import jsdefn
from .dotty.tools.sjs.ir import Trees as js

object JSSymUtils:
    """ Additional extensions for `Symbol`s that are only relevant for Scala.js."""
    enum JSName:
        """ The result type for `sym.jsName`.

            It is either a literal string, or a computed name represented by a reference
            to a static `Symbol` (a `dotc.core.Symbols.Symbol`, not a `js.Symbol`).
        """
        case Literal(name: String)
        case Computed(sym: Symbol)

        def displayName(using Context): String =
            match self:
            case Literal(name): name
            case Computed(sym): sym.fullName.toString()

    enum JSCallingConvention:
        case Call, BracketAccess, BracketCall
        case Method(name: JSName)
        case Property(name: JSName)
        case UnaryOp(code: js.JSUnaryOp.Code)
        case BinaryOp(code: js.JSBinaryOp.Code)

        def displayName(using Context): String =
            match self:
            case Call: "function application"
            case BracketAccess: "bracket access"
            case BracketCall: "bracket call"
            case Method(name): "method '" + name.displayName + "'"
            case Property(name): "property '" + name.displayName + "'"
            case UnaryOp(code): "unary operator"
            case BinaryOp(code): "binary operator"

    object JSCallingConvention:
        def of(sym: Symbol)(using Context): JSCallingConvention =
            assert(sym.isTerm, s"got non-term symbol: {sym}")
            if (isJSBracketAccess(sym)): BracketAccess
            else if (isJSBracketCall(sym)): BracketCall
            else:
                def default =
                    jsName = sym.jsName
                    if (sym.isJSProperty): Property(jsName) else: Method(jsName)

                if (not sym.hasAnnotation(jsdefn.JSNameAnnot)):
                    lazy val pc = sym.info.paramNamess.map(_.size).sum
                    match sym.name:
                    case nme.apply: Call
                    case JSUnaryOpMethodName(code, defaultsToOp) if (defaultsToOp or sym.hasAnnotation(jsdefn.JSOperatorAnnot)) and pc == 0:
                        UnaryOp(code)
                    case JSBinaryOpMethodName(code, defaultsToOp) if (defaultsToOp or sym.hasAnnotation(jsdefn.JSOperatorAnnot)) and pc == 1:
                        BinaryOp(code)
                    case _: default
                else: default

    class JSParamInfo(val info: Type, val repeated: Boolean = False, val capture: Boolean = False):
        """ Info about a Scala method param when called as JS method.

            @param info
              Parameter type (type of a single element if repeated).
            @param repeated
              Whether the parameter is repeated.
            @param capture
              Whether the parameter is a capture.
        """
        override def toString(): String = s"ParamSpec({info}, repeated = {repeated}, capture = {capture})"

    extension (sym: Symbol):
        def isJSType(using Context): Boolean =
            """ Is this symbol a JavaScript type?"""
            sym.hasAnnotation(jsdefn.JSTypeAnnot)

        def isNonNativeJSClass(using Context): Boolean =
            """ Is this symbol a non-native JS class?"""
            sym.isJSType and not sym.hasAnnotation(jsdefn.JSNativeAnnot)

        def isNestedJSClass(using Context): Boolean =
            """ Is this symbol a nested JS class, i.e., an inner or local JS class?"""
            not sym.isStatic and sym.isJSType

        def isJSExposed(using Context): Boolean =
            """ Tests whether the given member is exposed, i.e., whether it was
                originally a public or protected member of a non-native JS class.
            """
            not sym.`is`(Bridge)
            and (sym.hasAnnotation(jsdefn.ExposedJSMemberAnnot) or (sym.`is`(Accessor) and sym.field.hasAnnotation(jsdefn.ExposedJSMemberAnnot)))

        def isJSGetter(using Context): Boolean =
            """ Should this symbol be translated into a JS getter?"""
            sym.`is`(Module) or not sym.`is`(Method)
            or (sym.info.firstParamTypes.isEmpty and atPhaseNoLater(erasurePhase)(sym.info.isParameterless))

        def isJSSetter(using Context): Boolean =
            """ Should this symbol be translated into a JS setter?"""
            sym.originalName.isSetterName and sym.`is`(Method)

        def isJSProperty(using Context): Boolean =
            """ Is this symbol a JS getter or setter?"""
            sym.isJSGetter or sym.isJSSetter

        def isJSBracketAccess(using Context): Boolean =
            """ Should this symbol be translated into a JS bracket access?"""
            sym.hasAnnotation(jsdefn.JSBracketAccessAnnot)

        def isJSBracketCall(using Context): Boolean =
            """ Should this symbol be translated into a JS bracket call?"""
            sym.hasAnnotation(jsdefn.JSBracketCallAnnot)

        def jsCallingConvention(using Context): JSCallingConvention = JSCallingConvention.of(sym)

        def hasJSCallCallingConvention(using Context): Boolean =
            sym.jsCallingConvention == JSCallingConvention.Call

        def jsName(using Context): JSName =
            """ Gets the unqualified JS name of the symbol.

                If it is not explicitly specified with an `@JSName` annotation, the
                JS name is inferred from the Scala name.
            """
            sym.getAnnotation(jsdefn.JSNameAnnot).fold[JSName](JSName.Literal(defaultJSName)): annotation =>
                match annotation.argumentConstantString(0):
                case Some(name): JSName.Literal(name)
                case `None`: JSName.Computed(annotation.arguments.head.symbol)

        def defaultJSName(using Context): String =
            if (sym.isTerm): sym.asTerm.name.unexpandedName.getterName.toString()
            else: sym.name.unexpandedName.stripModuleClassSuffix.toString()

        def jsParamInfos(using Context): List[JSParamInfo] =
            assert(sym.`is`(Method), s"trying to take JS param info of non-method: {sym}")

            def paramNamesAndTypes(using Context): List[(Names.TermName, Type)] =
                sym.info.paramNamess.flatten.zip(sym.info.paramInfoss.flatten)

            paramInfosAtElimRepeated =
                atPhase(elimRepeatedPhase):
                    # See also JSCodeGen.genActualArgs
                    list =
                        paramNamesAndTypes.traverse:
                            case (name, info):
                                yield:
                                    v = if (info.isRepeatedParam): Some(TypeErasure.erasure(info.repeatedToSingle)) else: `None`
                                    (name, v)

                    list.toMap

            paramInfosAtElimEVT = atPhase(elimErasedValueTypePhase)(paramNamesAndTypes.toMap)
            paramNamesAndTypes.traverse:
                case (paramName, paramInfoNow):
                    yield:
                        match paramInfosAtElimRepeated.get(paramName):
                        case `None`:
                            # This is a capture parameter introduced by erasure or lambdalift
                            new JSParamInfo(paramInfoNow, capture = True)
                        case Some(Some(info)): new JSParamInfo(info, repeated = True)
                        case Some(`None`):
                            info = paramInfosAtElimEVT.getOrElse(paramName, paramInfoNow)
                            new JSParamInfo(info)

        def sjsNeedsField(using Context): Boolean =
            """ Tests whether the semantics of Scala.js require a field for this symbol,
                irrespective of any optimization we think we can do.

                This is the case if one of the following is true:

                - it is a member of a JS type, since it needs to be visible as a JavaScript field
                - is is exported as static member of the companion class, since it needs to be visible as a JavaScript static field
                - it is exported to the top-level, since that can only be done as a true top-level variable, i.e., a field
            """
            ctx.settings.scalajs.value
            and (sym.owner.isJSType or sym.hasAnnotation(jsdefn.JSExportTopLevelAnnot) or sym.hasAnnotation(jsdefn.JSExportStaticAnnot))
        end sjsNeedsField

    private object JSUnaryOpMethodName:
        """ Extractor for a `TermName` that *may* be a JS unary operator.

            If it may be a JS unary operator, then a method with that name may have
            the `@JSOperator` annotation, and it will be treated as such.

            If a method has neither `@JSName` nor `@JSOperator`, then a default is
            chosen. If the `Boolean` value is `true`, the default is to treat the
            method as if it had `@JSOperator`. If it is `false`, the default is *not*
            to treat it as an operator.

            Currently, all JS unary operators default to `@JSOperator`.
        """
        private val map =
            Map(
                (nme.UNARY_+, (js.JSUnaryOp.+, True)),
                (nme.UNARY_-, (js.JSUnaryOp.-, True)),
                (nme.UNARY_~, (js.JSUnaryOp.~, True)),
                (nme.UNARY_!, (js.JSUnaryOp.!, True))
            )

        def unapply(name: TermName): Option[(js.JSUnaryOp.Code, Boolean)] = map.get(name)

    private object JSBinaryOpMethodName:
        """ Extractor for a `TermName` that *may* be a JS binary operator.

            If it may be a JS binary operator, then a method with that name may have
            the `@JSOperator` annotation, and it will be treated as such.

            If a method has neither `@JSName` nor `@JSOperator`, then a default is
            chosen. If the `Boolean` value is `true`, the default is to treat the
            method as if it had `@JSOperator`. If it is `false`, the default is *not*
            to treat it as an operator.

            Most JS binary operators default to `@JSOperator`. Currently, the only
            exception is `**`, for backward compatibility reasons.
        """
        private val map =
            Map(
                (nme.ADD, (js.JSBinaryOp.+, True)),
                (nme.SUB, (js.JSBinaryOp.-, True)),
                (nme.MUL, (js.JSBinaryOp.*, True)),
                (nme.DIV, (js.JSBinaryOp./, True)),
                (nme.MOD, (js.JSBinaryOp.%, True)),
                (nme.LSL, (js.JSBinaryOp.<<, True)),
                (nme.ASR, (js.JSBinaryOp.>>, True)),
                (nme.LSR, (js.JSBinaryOp.>>>, True)),
                (nme.OR, (js.JSBinaryOp.|, True)),
                (nme.AND, (js.JSBinaryOp.&, True)),
                (nme.XOR, (js.JSBinaryOp.^, True)),
                (nme.LT, (js.JSBinaryOp.<, True)),
                (nme.LE, (js.JSBinaryOp.<=, True)),
                (nme.GT, (js.JSBinaryOp.>, True)),
                (nme.GE, (js.JSBinaryOp.>=, True)),
                (nme.ZAND, (js.JSBinaryOp.&&, True)),
                (nme.ZOR, (js.JSBinaryOp.||, True)),
                (termName("**"), (js.JSBinaryOp.**, False))
            )

        def unapply(name: TermName): Option[(js.JSBinaryOp.Code, Boolean)] = map.get(name)
