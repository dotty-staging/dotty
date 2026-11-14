# package dotty.tools.dotc
# package transform
# package init
from core import *
from Contexts import *
from Types import *
from Symbols import *
from StdNames import *
from ast.tpd import *
import reporting.trace as log
import config.Printers.init as printer
from Trace import *

object Util:
    case class TastyTreeException(msg: String) extends RuntimeException(msg):
        """Exception used for errors encountered when reading TASTy."""

    case class TraceValue[T](value: T, trace: Trace):
        """Utility definition used for better error-reporting of argument errors"""

    def typeRefOf(tp: Type)(using Context): TypeRef =
        match tp.dealias.typeConstructor:
        case (tref: TypeRef): tref
        case RefinedType(parent, _, _): typeRefOf(parent)
        case (hklambda: HKTypeLambda): typeRefOf(hklambda.resType)

    opaque type Arg = Tree | ByNameArg
    case class ByNameArg(tree: Tree)

    object Arg:
        def apply(tree: Tree): Arg = tree

    extension (arg: Arg):
        def isByName = arg.isInstanceOf[ByNameArg]

        def tree: Tree =
            match arg:
            case (t: Tree): t
            case ByNameArg(t): t

    object Call:
        def unapply(tree: Tree)(using Context): Option[(Tree, List[List[Arg]])] =
            match tree:
            case Apply(fn, args):
                val argTps =
                    match fn.tpe.widen:
                    case (mt: MethodType): mt.paramInfos

                if (args.size != argTps.size):
                    report.warning:
                        "[Internal error] Number of arguments do not match number of argument types in " + tree.symbol.name

                val normArgs: List[Arg] =
                    args.zip(argTps).map:
                        case (arg, _: ExprType): ByNameArg(arg)
                        case (arg, _): arg

                match unapply(fn):
                case Some((ref, args0)): Some((ref, args0 :+ normArgs))
                case `None`: `None`
            case TypeApply(fn, targs): unapply(fn)
            case (ref: RefTree) if ref.symbol.`is`(Flags.Method): Some((ref, Nil))
            case (ref: RefTree) if ref.tpe.widenSingleton.isInstanceOf[MethodicType]:
                # for polymorphic method with no `apply` symbol; see tests/init/pos/interleaving-overload.scala
                Some((ref, Nil))
            case _: `None`

    object NewExpr:
        def unapply(tree: Tree)(using Context): Option[(TypeRef, New, Symbol, List[List[Arg]])] =
            match tree:
            case Call(Select(newTree: New, init) as fn, argss) if init == nme.CONSTRUCTOR:
                val tref = typeRefOf(newTree.tpe)
                Some((tref, newTree, fn.symbol, argss))
            case _: `None`

    object PolyFun:
        def unapply(tree: Tree)(using Context): Option[DefDef] =
            match tree:
            case Block((cdef: TypeDef) :: Nil, Typed(NewExpr(tref, _, _, _), _)) if tref.symbol.isAnonymousClass and tref <:< defn.PolyFunctionType:
                val body = cdef.rhs.asInstanceOf[Template].body
                val apply = body.head.asInstanceOf[DefDef]
                Some(apply)
            case _: `None`

    object TypeCast:
        def unapply(tree: Tree)(using Context): Option[(Tree, Type)] =
            match tree:
            case TypeApply(Select(qual, _), typeArgs) if tree.symbol.isTypeCast: Some(qual, typeArgs.head.tpe)
            case _: `None`

    def resolve(cls: ClassSymbol, sym: Symbol)(using Context): Symbol =
        log("resove " + cls + ", " + sym, printer, (_: Symbol).show):
            if sym.isEffectivelyFinal: sym else: sym.matchingMember(cls.appliedRef)

    extension (sym: Symbol):
        def hasSource(using Context): Boolean = not sym.`is`(Flags.JavaDefined) and not sym.defTree.isEmpty
        def isStaticObject(using Context) = sym.`is`(Flags.Module, butNot = Flags.Package) and sym.isStatic

    def isConcreteClass(cls: ClassSymbol)(using Context) =
        val instantiable: Boolean =
            cls.`is`(Flags.Module) or not cls.isOneOf(Flags.AbstractOrTrait) and:
                # see `Checking.checkInstantiable` in typer
                val tp = cls.appliedRef
                val stp = SkolemType(tp)
                val selfType = cls.givenSelfType.asSeenFrom(stp, cls)
                not selfType.exists or stp <:< selfType

        # A concrete class may not be instantiated if the self type is not satisfied
        instantiable

    def isMutable(cls: ClassSymbol)(using Context): Boolean =
        cls.classInfo.decls.exists(_.isMutableVarOrAccessor)
        or cls.parentSyms.exists(parentCls => isMutable(parentCls.asClass))
    """Whether the class or its super class/trait contains any mutable fields?"""
