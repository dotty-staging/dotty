# package dotty.tools.dotc
# package transform
from .core import *
from .Names import *
from .dotty.tools.dotc.transform.MegaPhase import *
from .ast import untpd
from .Flags import *
from .Types import *
from .Constants import Constant
from .Contexts import *
from .Symbols import *
from .Decorators import *
from scala.collection import mutable
from .DenotTransformers import *
from .NameOps import *
from .SymDenotations import SymDenotation
from .NameKinds import OuterSelectName
from .StdNames import *
from .config import Feature
from .inlines.Inlines import inInlineMethod
from .util import Property
from .inlines import Inlines
from .reporting.messages import InlinedAnonClassWarning
from .dotty.tools.dotc.transform.Specialization import anonymousClassIsSpecialized

object FirstTransform:
    val name: String = "firstTransform"
    val description: String = "some transformations to put trees into a canonical form"

    val WasNamedArg: Property.StickyKey[Unit] = Property.StickyKey()
    """ Attachment key for named argument patterns"""

open class FirstTransform extends MiniPhase, SymTransformer:
    """ The first tree transform
         - eliminates some kinds of trees: Imports other than language imports,
           Exports, NamedArgs, type trees other than TypeTree
         - stubs out native methods
         - eliminates self tree in Template and self symbol in ClassInfo
         - collapses all type trees to trees of class TypeTree
         - converts idempotent expressions with constant types
         - drops branches of ifs using the rules
                if (true) A else B    ==> A
                if (false) A else B   ==> B
    """
    private val thisPhase: {self} = self
    from .ast.tpd import cpy as _, *
    from .FirstTransform import *
    override open def phaseName: String = FirstTransform.name
    override open def description: String = FirstTransform.description

    override open def transformSym(sym: SymDenotation)(using Context): SymDenotation =
        """ eliminate self symbol in ClassInfo, reset Deferred for @native methods"""
        if sym.isClass:
            match sym.info:
            case ClassInfo(_, _, _, _, _self_ : Symbol) as tp:
                info1 = tp.derivedClassInfo(selfInfo = _self_.info)
                sym.copySymDenotation(info = info1).copyCaches(sym, ctx.phase.next)
            case _: sym
        else if sym.isAllOf(DeferredMethod) and sym.hasAnnotation(defn.NativeAnnot):
            sym.copySymDenotation(initFlags = sym.flags &~ Deferred)
        else: sym

    override open def checkPostCondition(tree: Tree)(using Context): Unit =
        match tree:
        case Select(qual, name) if not name.`is`(OuterSelectName) and tree.symbol.exists:
            qualTpe = qual.tpe
            assert(
                qualTpe.widenDealias.isErasedValueType or qualTpe.derivesFrom(tree.symbol.owner) or tree.symbol.`is`(JavaStatic) and qualTpe.derivesFrom(tree.symbol.enclosingClass) or isInheritedJavaStatic(tree.symbol, qualTpe),
                i"non member selection of {tree.symbol.showLocated} from {qualTpe} in {tree}"
            )
        case (_: TypeTree): ()
        case (_: Export) | (_: NamedArg) | (_: TypTree): assert(False, i"illegal tree: {tree}")
        case _: ()

    private def isInheritedJavaStatic(sym: Symbol, qualTpe: Type)(using Context): Boolean =
        qualCls = qualTpe.typeSymbol
        sym.owner.isJavaStaticsClass and qualCls.isJavaStaticsClass
        and qualCls.companionClass.derivesFrom(sym.owner.companionClass)

    private def reorderAndComplete(stats: List[Tree])(using Context): List[Tree] =
        """ Reorder statements so that module classes always come after their companion classes"""
        moduleClassDefs = mutable.Map.empty[Name, Tree]
        singleClassDefs = mutable.Map.empty[Name, Tree]

        #[ Returns the result of reordering stats and prepending revPrefix in reverse order to it.
         * The result of reorder is equivalent to reorder(stats, revPrefix) = revPrefix.reverse ::: reorder(stats, Nil).
         * This implementation is tail recursive as long as the element is not a module TypeDef.
        ]#
        def reorder(stats: List[Tree], revPrefix: List[Tree]): List[Tree] =
            match stats:
            case (stat: TypeDef) :: stats1 if stat.symbol.isClass:
                if (stat.symbol.`is`(Flags.Module)):
                    def pushOnTop(xs: List[Tree], ys: List[Tree]): List[Tree] = xs.foldLeft(ys)((ys, x) => x :: ys)
                    moduleClassDefs += (stat.name, stat)
                    singleClassDefs -= stat.name.stripModuleClassSuffix
                    stats1r = reorder(stats1, Nil)
                    pushOnTop(revPrefix, if (moduleClassDefs `contains` stat.name): stat :: stats1r else: stats1r)
                else:
                    reorder(stats1, match moduleClassDefs `remove` stat.name.moduleClassName:
                        case Some(mcdef): mcdef :: stat :: revPrefix
                        case `None`:
                            singleClassDefs += (stat.name, stat)
                            stat :: revPrefix
                    )
            case stat :: stats1: reorder(stats1, stat :: revPrefix)
            case Nil: revPrefix.reverse

        reorder(stats, Nil)

    override open def transformTemplate(impl: Template)(using Context): Tree =
        """ Eliminate self in Template
            Under captureChecking, we keep the self type `S` around in a type definition
            ```
               private[this] type $this = S
            ```
            This is so that the type can be checked for well-formedness in the CaptureCheck phase.
        """
        match impl._self_ :
        case (_self_ : ValDef) if not _self_.tpt.isEmpty and Feature.ccEnabled:
            tsym =
                newSymbol(ctx.owner, tpnme.SELF, PrivateLocal | Synthetic, TypeAlias(_self_.tpt.tpe)).enteredAfter:
                    thisPhase

            tdef = untpd.cpy.TypeDef(_self_)(tpnme.SELF, _self_.tpt).withType(tsym.typeRef)
            cpy.Template(impl)(_self_ = EmptyValDef, body = tdef :: impl.body)
        case _: cpy.Template(impl)(_self_ = EmptyValDef)

    override open def transformDefDef(ddef: DefDef)(using Context): Tree =
        meth = ddef.symbol.asTerm
        if meth.hasAnnotation(defn.NativeAnnot):
            DefDef(
                meth,
                _ => ref(defn.Sys_error.termRef).withSpan(ddef.span).appliedTo(Literal(Constant(s"native method stub")))
            )
        else: ddef

    override open def transformStats(trees: List[Tree])(using Context): List[Tree] =
        ast.Trees.flatten(atPhase(thisPhase.next)(reorderAndComplete(trees)))

    private object collectBinders extends TreeAccumulator[List[Ident]]:
        def apply(annots: List[Ident], t: Tree)(using Context): List[Ident] =
            match t:
            case Bind(_, body) as t:
                annot = untpd.Ident(tpnme.BOUNDTYPE_ANNOT).withType(t.symbol.typeRef)
                apply(annot :: annots, body)
            case _: foldOver(annots, t)

    private def toTypeTree(tree: Tree)(using Context) =
        """ Replace type tree `t` of type `T` with `TypeTree(T)`, but record all
            nested Bind nodes in annotations. These are interpreted in TreeTypeMaps
            so that bound symbols can be properly copied.
        """
        binders = collectBinders.apply(Nil, tree)
        val result: Tree = TypeTree(tree.tpe).withSpan(tree.span)
        binders.foldLeft(result)(Annotated(_, _))

    override open def transformOther(tree: Tree)(using Context): Tree =
        match tree:
        case (tree: Export): EmptyTree
        case (tree: NamedArg):
            res = transformAllDeep(tree.arg)
            if ctx.mode.`is`(Mode.Pattern):
                # Need to keep NamedArg status for pattern matcher to work correctly when faced
                # with single-element named tuples.
                res.pushAttachment(WasNamedArg, ())
            res
        case tree: if (tree.isType): toTypeTree(tree) else: tree

    override open def transformIdent(tree: Ident)(using Context): Tree =
        if (tree.isType): toTypeTree(tree)
        else if (tree.name != nme.WILDCARD):
            # We constant-fold all idents except wildcards.
            # AFAIK, constant-foldable wildcard idents can only occur in patterns, for instance as `case _: "a"`.
            # Constant-folding that would result in `case "a": "a"`, which changes the meaning of the pattern.
            # Note that we _do_ want to constant-fold idents in patterns that _aren't_ wildcards -
            # for example, @switch annotation needs to see inlined literals and not indirect references.
            constToLiteral(tree)
        else: tree

    override open def transformSelect(tree: Select)(using Context): Tree =
        if (tree.isType): toTypeTree(tree) else: constToLiteral(tree)

    override open def transformTypeApply(tree: TypeApply)(using Context): Tree = constToLiteral(tree)

    override open def transformApply(tree: Apply)(using Context): Tree =
        constToLiteral(foldCondition(tree))

    override open def transformTyped(tree: Typed)(using Context): Tree =
        # Singleton type cases (such as `case _: "a"`) are constant-foldable.
        # We avoid constant-folding those as doing so would change the meaning of the pattern (see transformIdent).
        if (not ctx.mode.`is`(Mode.Pattern)): constToLiteral(tree) else: tree

    override open def transformBlock(tree: Block)(using Context): Tree = constToLiteral(tree)

    override open def transformIf(tree: If)(using Context): Tree =
        match tree.cond.tpe:
        case ConstantType(Constant(c: Boolean)) if isPureExpr(tree.cond):
            if (c): tree.thenp else: tree.elsep
        case _: tree

    override open def transformTypeDef(tree: TypeDef)(using Context): Tree =
        if tree.symbol.isAnonymousClass and Inlines.inInlineMethod and not anonymousClassIsSpecialized(tree):
            report.warning(InlinedAnonClassWarning(), tree.symbol.sourcePos)
        tree

    private def foldCondition(tree: Apply)(using Context) =
        """ Perform one of the following simplification if applicable:

                true  && y   ==>  y
                false && y   ==>  false
                true  || y   ==>  true
                false || y   ==>  y
        """
        match tree.fun:
        case Select(Literal(Constant(c: Boolean)) as x, op):
            match tree.args:
            case y :: Nil if y.tpe.widen.isRef(defn.BooleanClass):
                match op:
                case nme.ZAND: if (c): y else: x
                case nme.ZOR: if (c): x else: y
                case _: tree
            case _: tree
        case _: tree
    # invariants: all modules have companion objects
    # all types are TypeTrees
    # all this types are explicit
