# package dotty.tools
# package dotc
# package magic
from .core import *
from .ast import *
from .ast.Desugar import desugar
from .util.Spans import *
from .Types import *
from .Contexts import *
from .Constants import *
from .Names import *
from .NameOps import *
from .Flags import *
from .Symbols import *
from .StdNames import *
from .Trees import *
from .ContextOps import *
from .Decorators import *
from .Annotations import Annotation
from .NameKinds import UniqueName, ContextBoundParamName, ContextFunctionParamName, DefaultGetterName, WildcardParamName, TempResultName, ExceptionBinderName
from .typer import Namer, Checking
from .util import Chars, NoSourcePosition, Property, SourceFile, SourcePosition, SrcPos
from .config import Feature, Config
from .config.Feature import sourceVersion, migrateTo3, enabled
from .config.SourceVersion import *
from .collection import mutable
from .mutable import ListBuffer
from .reporting import *
from .printing.Formatting import hl
from .config import Printers
from .parsing import Parsers
from .magic.Tokens import symbolicCompareOperatorNames
from .util.chaining import *
from .collection.immutable import BitSet
from .desugar import *

object MagicDesugar:
    """ The desugarer for Magic units."""
    from .untpd import *

    def desugarExcept(tree: Except)(using Context): CaseDef =
        """ `except T as x: rhs`  ==>  `case x: T => rhs`
            `except T: rhs`       ==>  `case ex$N: T => rhs`
            `except: rhs`         ==>  `case ex$N @ _ => rhs`
            where `ex$N` is a fresh name, which a bare `raise` in `rhs` rethrows.
        """
        id = if tree.id.name == nme.WILDCARD: cpy.Ident(tree.id)(ExceptionBinderName.fresh()) else: tree.id

        pat =
            if tree.tpt.isEmpty:
                # An explicit Bind, since the fresh binder name is not a variable
                # pattern for `isVarPattern`, which accepts only simple names.
                Bind(id.name, Ident(nme.WILDCARD).withSpan(id.span)).withSpan(id.span)
            else: Typed(id, tree.tpt)

        CaseDef(pat, EmptyTree, tree.rhs).withSpan(tree.span)

    def letBind(tree: Tree)(within: Tree => Tree)(using Context) =
        match tree:
        case (tree: Ident) if tree.name.`is`(TempResultName): within(tree)
        case _:
            vdef = ValDef(TempResultName.fresh(), TypeTree(), tree).withSpan(tree.span)
            Block(vdef :: Nil, within(Ident(vdef.name).withSpan(tree.span)))

    def infixOp(tree: InfixOp)(using Context): Tree =
        val untpd.InfixOp(l, op, r) = tree
        if op.isBackquoted or op.name.isTypeName: tree
        else:
            match op.name:
            case nme.`or`:
                Apply(Apply(ref(defn.Magic_or).withSpan(op.span), l).withSpan(l.span.union(op.span)), r).withSpan:
                    tree.span
            case nme.`and`:
                Apply(Apply(ref(defn.Magic_and).withSpan(op.span), l).withSpan(l.span.union(op.span)), r).withSpan:
                    tree.span
            case nme.`in`: tree
            case nme.not_in:
                apply(PrefixOp(cpy.Ident(op)(nme.`not`), cpy.InfixOp(tree)(l, cpy.Ident(op)(nme.`in`), r)))
            case nme.`is`:
                Apply(Apply(ref(defn.Magic_is).withSpan(op.span), l).withSpan(l.span.union(op.span)), r).withSpan:
                    tree.span
            case nme.is_not: cpy.InfixOp(tree)(l, cpy.Ident(op)(nme.ne), r)
            case _ if symbolicCompareOperatorNames.contains(op.name.asTermName):
                match l:
                case InfixOp(ll, lop, m) if not lop.isBackquoted and symbolicCompareOperatorNames.contains(lop.name.asTermName):
                    letBind(ll): l1 =>
                        letBind(m): m1 =>
                            cpy.InfixOp(tree)(InfixOp(l1, lop, m1), Ident(nme.`and`).withSpan(m.span), InfixOp(m1, op, r))
                case _: tree
            case _: tree

    def collectionLiteral(tree: untpd.CollectionLiteral, pt: Type)(using Context): Tree =
        def toPair(t: untpd.Tree): untpd.Tree =
            match t:
            case Thicket(kv): cpy.Tuple(t)(kv)
            case _: t

        def isDict(tree: untpd.CollectionLiteral) =
            match tree.exprs:
            case (elem: Thicket) :: _: True
            case _: False

        match tree.exprs:
        case (untpd.PostfixFor(pat, enums) as expr) :: Nil: magicCpy.PostfixFor(tree)(toPair(pat), enums)
        case exprs:
            collModule =
                pt.classSymbol.companionModule.suchThat(modul => modul.info.member(nme.apply).hasAltWith(app => app.info.isVarArgsMethod)).orElse:
                    if tree.seq: if ctx.mode.`is`(Mode.Pattern): defn.SeqModule else: defn.IArrayModule
                    else if isDict(tree): defn.MapClass.companionModule
                    else: defn.SetClass.companionModule

            coll = untpd.ref(collModule.symbol)
            # In a pattern, `C.apply(...)` would look for an extractor in `C.apply`
            untpd.Apply(
                if ctx.mode.`is`(Mode.Pattern): coll else: untpd.Select(coll, nme.apply),
                tree.exprs.map(toPair)
            )

    def preprocessTemplate(impl: Template)(using Context): Template =
        """ Move self def, derive clauses, and uses clauses in template
            body to template fields. Drop `pass` statements, which are needed
            only for anonymous classes with otherwise empty bodies.
        """
        if ctx.compilationUnit.isMagic:
            var selfDef := impl._self_
            derives = ListBuffer[Tree]()
            usages = ListBuffer[UseRef]()

            body1 =
                impl.body.filter:
                    case ValDef(nme._self_, tpt, _):
                        selfDef := makeSelfDef(nme.WILDCARD, tpt)
                        False
                    case Derive(qualids):
                        derives ++= qualids
                        False
                    case (use: UseRef):
                        usages += use
                        False
                    case Ident(nme.pass): False
                    case _: True

            cpy.Template(impl)(
                derived = impl.derived ++ derives.toList ++ usages.toList,
                _self_ = selfDef,
                body = body1
            )
        else: impl

    def asToBind(tree: As)(using Context): Tree =
        """ The pattern `pat as id` as a bind of `id`"""
        val As(pat, id) = tree
        match pat:
        case Bind(nme.WILDCARD, pat1: Typed) as pat if pat.mods.`is`(Given):
            Bind(id.name, pat1).withMods(pat.mods).withSpan(tree.span)
        case pat: Bind(id.name, pat).withSpan(tree.span)

    def bindAsPatterns(pat: Tree)(using Context): Tree =
        """ `pat` with all `p as id` patterns replaced by binds. Needed for the patterns
            of pattern definitions, since `desugar.makePatDef` finds their variables
            among the binds before the patterns are typed.
        """
        mapper =
            new UntypedTreeMap():
                override def transform(tree: Tree)(using Context): Tree =
                    match tree:
                    case (tree: As): asToBind(magicCpy.As(tree)(transform(tree.expr), tree.id).asInstanceOf[As])
                    case _: super.transform(tree)

        mapper.transform(pat)

    def apply(tree: Tree, pt: Type = NoType)(using Context): Tree =
        """ Main desugaring method"""
        match tree:
        case Break(): Apply(ref(defn.magicBreak), Nil).withSpan(tree.span)
        case Continue(): Apply(ref(defn.magicContinue), Nil).withSpan(tree.span)
        case (tree: As): asToBind(tree)
        case TryExcept(expr, excepts, fin): Try(expr, excepts.map(desugarExcept), fin).withSpan(tree.span)
        case PostfixIf(expr, cond, elsep): If(cond, expr, elsep).withSpan(tree.span)
        case PostfixFor(expr: Tree, enums): desugar.apply(ForYield(enums, expr).withSpan(tree.span))
        case (coll: CollectionLiteral): collectionLiteral(coll, pt)
        case SetTypeTree(elems):
            if elems.isEmpty:
                makeRetaining(TypeTree(defn.Caps_CapSet.typeRef), Nil, tpnme.retains).withSpan(tree.span)
            else: elems.map(SingletonTypeTree).reduce[Tree](makeOrType).withSpan(tree.span)
        case Retains(tpt, capset):
            match capset:
            case SetTypeTree(refs): makeRetaining(tpt, refs, tpnme.retains).withSpan(tree.span)
            case EmptyTree: makeRetaining(tpt, Nil, tpnme.retainsCap).withSpan(tree.span)
        case ReadOnly(ref): Annotated(ref, makeReadOnlyAnnot()).withSpan(tree.span)
        case Only(ref, qualid): Annotated(ref, makeOnlyAnnot(qualid)).withSpan(tree.span)
        case Exclude(ref, qualid): Annotated(ref, makeExceptAnnot(qualid)).withSpan(tree.span)
        case PrefixOp(op: Ident, t):
            match op.name:
            case nme.raw.STAR: #[ spread `*xs` in an argument or `*ps` in a pattern  ==>  `xs: _*`, `ps: _*` ]# Typed(t, Ident(tpnme.WILDCARD_STAR).withSpan(op.span)).withSpan(tree.span)
            case tpnme.raw.STAR: #[ repeated parameter type `*T`  ==>  `T*` ]# desugar.apply(PostfixOp(t, op).withSpan(tree.span), pt)
            case nme.`not`: Apply(ref(defn.Magic_not).withSpan(op.span), t).withSpan(tree.span)
            case _: desugar.apply(tree, pt)
        case _: desugar.apply(tree, pt)
