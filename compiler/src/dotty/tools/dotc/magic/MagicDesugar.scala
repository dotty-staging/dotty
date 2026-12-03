package dotty.tools
package dotc
package magic

import core.*
import ast.*
import util.Spans.*, Types.*, Contexts.*, Constants.*, Names.*, NameOps.*, Flags.*
import Symbols.*, StdNames.*, Trees.*, ContextOps.*
import Decorators.*
import Annotations.Annotation
import NameKinds.{UniqueName, ContextBoundParamName, ContextFunctionParamName, DefaultGetterName, WildcardParamName, TempResultName, ExceptionBinderName}
import typer.{Namer, Checking}
import util.{Chars, NoSourcePosition, Property, SourceFile, SourcePosition, SrcPos}
import config.{Feature, Config}
import config.Feature.{sourceVersion, migrateTo3, enabled}
import config.SourceVersion.*
import collection.mutable, mutable.ListBuffer
import reporting.*
import printing.Formatting.hl
import config.Printers
import parsing.Parsers
import magic.Tokens.symbolicCompareOperatorNames
import util.chaining.*
import collection.immutable.BitSet
import desugar.*

/** The desugarer for Magic units. */
object MagicDesugar:
    import untpd.*

    /** `except T as x: rhs`  ==>  `case x: T => rhs`
     *  `except T: rhs`       ==>  `case ex$N: T => rhs`
     *  `except: rhs`         ==>  `case ex$N @ _ => rhs`
     *  where `ex$N` is a fresh name, which a bare `raise` in `rhs` rethrows.
     */
    def desugarExcept(tree: Except)(using Context): CaseDef =
        val id =
            if tree.id.name == nme.WILDCARD
            then cpy.Ident(tree.id)(ExceptionBinderName.fresh())
            else tree.id
        val pat =
            if tree.tpt.isEmpty then
                // An explicit Bind, since the fresh binder name is not a variable
                // pattern for `isVarPattern`, which accepts only simple names.
                Bind(id.name, Ident(nme.WILDCARD).withSpan(id.span)).withSpan(id.span)
            else Typed(id, tree.tpt)
        CaseDef(pat, EmptyTree, tree.rhs).withSpan(tree.span)

    def letBind(tree: Tree)(within: Tree => Tree)(using Context) =
        tree match
        case tree: Ident if tree.name.is(TempResultName) => within(tree)
        case _ =>
            val vdef = ValDef(TempResultName.fresh(), TypeTree(), tree).withSpan(tree.span)
            Block(vdef :: Nil, within(Ident(vdef.name).withSpan(tree.span)))

    def infixOp(tree: InfixOp)(using Context): Tree =
        val untpd.InfixOp(l, op, r) = tree
        if op.isBackquoted || op.name.isTypeName then tree
        else op.name match
        case nme.or =>
            Apply(Apply(ref(defn.Magic_or).withSpan(op.span), l).withSpan(l.span.union(op.span)), r).withSpan(tree.span)
        case nme.and =>
            Apply(Apply(ref(defn.Magic_and).withSpan(op.span), l).withSpan(l.span.union(op.span)), r).withSpan(tree.span)
        case nme.in =>
            tree
        case nme.not_in =>
            apply(
                PrefixOp(cpy.Ident(op)(nme.not),
                    cpy.InfixOp(tree)(l, cpy.Ident(op)(nme.in), r)))
        case nme.is =>
            Apply(Apply(ref(defn.Magic_is).withSpan(op.span), l).withSpan(l.span.union(op.span)), r).withSpan(tree.span)
        case nme.is_not =>
            cpy.InfixOp(tree)(l, cpy.Ident(op)(nme.ne), r)
        case _ if symbolicCompareOperatorNames.contains(op.name.asTermName) =>
            l match
            case InfixOp(ll, lop, m)
            if !lop.isBackquoted && symbolicCompareOperatorNames.contains(lop.name.asTermName) =>
                letBind(ll): l1 =>
                    letBind(m): m1 =>
                        cpy.InfixOp(tree)(
                            InfixOp(l1, lop, m1),
                            Ident(nme.and).withSpan(m.span),
                            InfixOp(m1, op, r))
            case _ => tree
        case _ =>
            tree

    def collectionLiteral(tree: untpd.CollectionLiteral, pt: Type)(using Context): Tree =
        def toPair(t: untpd.Tree): untpd.Tree =
            t match
            case Thicket(kv) => cpy.Tuple(t)(kv)
            case _ => t
        def isDict(tree: untpd.CollectionLiteral) = tree.exprs match
            case (elem: Thicket) :: _ => true
            case _ => false
        tree.exprs match
        case (expr @ untpd.PostfixFor(pat, enums)) :: Nil =>
            magicCpy.PostfixFor(tree)(toPair(pat), enums)
        case exprs =>
            val collModule =
                pt.classSymbol.companionModule.suchThat: modul =>
                    modul.info.member(nme.apply).hasAltWith: app =>
                        app.info.isVarArgsMethod
                .orElse:
                    if tree.seq then
                        if ctx.mode.is(Mode.Pattern) then defn.SeqModule
                        else defn.IArrayModule
                    else if isDict(tree) then defn.MapClass.companionModule
                    else defn.SetClass.companionModule
            val coll = untpd.ref(collModule.symbol)
            untpd.Apply(
                // In a pattern, `C.apply(...)` would look for an extractor in `C.apply`
                if ctx.mode.is(Mode.Pattern) then coll else untpd.Select(coll, nme.apply),
                tree.exprs.map(toPair))

    /** Move self def, derive clauses, and uses clauses in template
     *  body to template fields. Drop `pass` statements, which are needed
     *  only for anonymous classes with otherwise empty bodies.
     */
    def preprocessTemplate(impl: Template)(using Context): Template =
        if ctx.compilationUnit.isMagic then
            var selfDef = impl.self
            val derives = ListBuffer[Tree]()
            val usages = ListBuffer[UseRef]()
            val body1 = impl.body.filter:
                case ValDef(nme.self, tpt, _) =>
                    selfDef = makeSelfDef(nme.WILDCARD, tpt)
                    false
                case Derive(qualids) =>
                    derives ++= qualids
                    false
                case use: UseRef =>
                    usages += use
                    false
                case Ident(nme.pass) =>
                    false
                case _ =>
                    true
            cpy.Template(impl)(
                derived = impl.derived ++ derives.toList ++ usages.toList,
                self = selfDef,
                body = body1)
        else impl

    /** The pattern `pat as id` as a bind of `id` */
    def asToBind(tree: As)(using Context): Tree =
        val As(pat, id) = tree
        pat match
        case pat @ Bind(nme.WILDCARD, pat1: Typed) if pat.mods.is(Given) =>
            Bind(id.name, pat1).withMods(pat.mods).withSpan(tree.span)
        case pat =>
            Bind(id.name, pat).withSpan(tree.span)

    /** `pat` with all `p as id` patterns replaced by binds. Needed for the patterns
     *  of pattern definitions, since `desugar.makePatDef` finds their variables
     *  among the binds before the patterns are typed.
     */
    def bindAsPatterns(pat: Tree)(using Context): Tree =
        val mapper = new UntypedTreeMap():
            override def transform(tree: Tree)(using Context): Tree = tree match
                case tree: As => asToBind(magicCpy.As(tree)(transform(tree.expr), tree.id).asInstanceOf[As])
                case _ => super.transform(tree)
        mapper.transform(pat)

    /** Main desugaring method */
    def apply(tree: Tree, pt: Type = NoType)(using Context): Tree =
        tree match
        case Break() =>
            Apply(ref(defn.magicBreak), Nil).withSpan(tree.span)
        case Continue() =>
            Apply(ref(defn.magicContinue), Nil).withSpan(tree.span)
        case tree: As =>
            asToBind(tree)
        case TryExcept(expr, excepts, fin) =>
            Try(expr, excepts.map(desugarExcept), fin).withSpan(tree.span)
        case PostfixIf(expr, cond, elsep) =>
            If(cond, expr, elsep).withSpan(tree.span)
        case PostfixFor(expr: Tree, enums) =>
            desugar.apply(ForYield(enums, expr).withSpan(tree.span))
        case coll: CollectionLiteral =>
            collectionLiteral(coll, pt)
        case SetTypeTree(elems) =>
            if elems.isEmpty
            then makeRetaining(TypeTree(defn.Caps_CapSet.typeRef), Nil, tpnme.retains).withSpan(tree.span)
            else elems.map(SingletonTypeTree).reduce[Tree](makeOrType).withSpan(tree.span)
        case Retains(tpt, capset) =>
            capset match
            case SetTypeTree(refs) => makeRetaining(tpt, refs, tpnme.retains).withSpan(tree.span)
            case EmptyTree => makeRetaining(tpt, Nil, tpnme.retainsCap).withSpan(tree.span)
        case ReadOnly(ref) =>
            Annotated(ref, makeReadOnlyAnnot()).withSpan(tree.span)
        case Only(ref, qualid) =>
            Annotated(ref, makeOnlyAnnot(qualid)).withSpan(tree.span)
        case Exclude(ref, qualid) =>
            Annotated(ref, makeExceptAnnot(qualid)).withSpan(tree.span)
        case PrefixOp(op: Ident, t) =>
            op.name match
            case nme.raw.STAR => // spread `*xs` in an argument or `*ps` in a pattern  ==>  `xs: _*`, `ps: _*`
                Typed(t, Ident(tpnme.WILDCARD_STAR).withSpan(op.span)).withSpan(tree.span)
            case tpnme.raw.STAR => // repeated parameter type `*T`  ==>  `T*`
                desugar.apply(PostfixOp(t, op).withSpan(tree.span), pt)
            case nme.not =>
                Apply(ref(defn.Magic_not).withSpan(op.span), t).withSpan(tree.span)
            case _ =>
                desugar.apply(tree, pt)
        case _ =>
            desugar.apply(tree, pt)






