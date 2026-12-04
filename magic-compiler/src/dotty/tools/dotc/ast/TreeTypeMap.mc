# package dotty.tools
# package dotc
# package ast
from .core import *
from .core.TypeErrors import TypeError
from .Types import *
from .Contexts import *
from .Flags import *
from .Symbols import *
from .Annotations import *
from .Trees import *
from .Symbols import *
from .Constants import Constant
from .Decorators import *

open class TreeTypeMap(open val typeMap: Type => Type = IdentityTypeMap, open val treeMap: tpd.Tree => tpd.Tree = identity, open val oldOwners: List[Symbol] = Nil, open val newOwners: List[Symbol] = Nil, open val substFrom: List[Symbol] = Nil, open val substTo: List[Symbol] = Nil, cpy: tpd.TreeCopier = tpd.cpy)(using Context) extends tpd.TreeMap(cpy):
    """ A map that applies three functions and a substitution together to a tree and
        makes sure they are coordinated so that the result is well-typed. The functions are
        @param typeMap   A function from Type to Type that gets applied to the
                         type of every tree node and to all locally defined symbols,
                         followed by the substitution [substFrom := substTo].
        @param treeMap   A transformer that translates all encountered subtrees in
                         prefix traversal orders
        @param oldOwners Previous owners. If a top-level local symbol in the mapped tree
                         has one of these as an owner, the owner is replaced by the corresponding
                         symbol in `newOwners`.
        @param newOwners New owners, replacing previous owners.
        @param substFrom The symbols that need to be substituted.
        @param substTo   The substitution targets.

        The reason the substitution is broken out from the rest of the type map is
        that all symbols have to be substituted at the same time. If we do not do this,
        we risk data races on named types. Example: Say we have `outer#1.inner#2` and we
        have two substitutions S1 = [outer#1 := outer#3], S2 = [inner#2 := inner#4] where
        hashtags precede symbol ids. If we do S1 first, we get outer#2.inner#3. If we then
        do S2 we get outer#2.inner#4. But that means that the named type outer#2.inner
        gets two different denotations in the same period. Hence, if -Yno-double-bindings is
        set, we would get a data race assertion error.
    """
    from .tpd import *

    open def copy(typeMap: Type => Type, treeMap: Tree => Tree, oldOwners: List[Symbol], newOwners: List[Symbol], substFrom: List[Symbol], substTo: List[Symbol])(using Context): TreeTypeMap =
        new TreeTypeMap(typeMap, treeMap, oldOwners, newOwners, substFrom, substTo)

    open def mapOwner(sym: Symbol): Symbol = sym.subst(oldOwners, newOwners)
    """ If `sym` is one of `oldOwners`, replace by corresponding symbol in `newOwners`"""

    private val mapOwnerThis =
        """ Replace occurrences of `This(oldOwner)` in some prefix of a type
            by the corresponding `This(newOwner)`.
        """
        new TypeMap:
            private def mapPrefix(`from`: List[Symbol], to: List[Symbol], tp: Type): Type =
                match `from`:
                case Nil: tp
                case (cls: ClassSymbol) :: from1: mapPrefix(from1, to.tail, tp.substThis(cls, to.head.thisType))
                case _ :: from1: mapPrefix(from1, to.tail, tp)

            def apply(tp: Type): Type =
                match tp:
                case (tp: NamedType): tp.derivedSelect(mapPrefix(oldOwners, newOwners, tp.prefix))
                case _: mapOver(tp)

    open def mapType(tp: Type): Type =
        substMap =
            new TypeMap():
                def apply(tp: Type): Type =
                    match tp:
                    case (tp: TermRef) if tp.symbol.isImport: mapOver(tp)
                    case tp: tp.substSym(substFrom, substTo)

        mapOwnerThis(substMap(typeMap(tp)))
    end mapType

    private def updateDecls(prevStats: List[Tree], newStats: List[Tree]): Unit =
        if (prevStats.isEmpty): assert(newStats.isEmpty)
        else:
            match prevStats.head:
            case (pdef: MemberDef):
                prevSym = pdef.symbol
                newSym = newStats.head.symbol
                newCls = newSym.owner.asClass
                if (prevSym != newSym): newCls.replace(prevSym, newSym)
            case _: ()
            updateDecls(prevStats.tail, newStats.tail)

    open def transformInlined(tree: Inlined)(using Context): Tree =
        val Inlined(call, bindings, expanded) = tree
        val (tmap1, bindings1) = transformDefs(bindings)
        expanded1 = tmap1.transform(expanded)
        cpy.Inlined(tree)(call, bindings1, expanded1)

    override open def transform(tree: Tree)(using Context): Tree =
        match treeMap(tree):
        case Template(constr, _, _self_, _) as impl:
            tmap = withMappedSyms(localSyms(impl :: _self_ :: Nil))
            cpy.Template(impl)(constr = tmap.transformSub(constr), parents = impl.parents.mapconserve(transform), _self_ = tmap.transformSub(_self_), body = impl.body.mapconserve(tmap.transform(_)(using ctx.withOwner(mapOwner(impl.symbol.owner))))).withType:
                tmap.mapType(impl.tpe)
        case tree1:
            match tree1.withType(mapType(tree1.tpe)):
            case (id: Ident):
                if needsSelect(id.tpe):
                    try: ref(id.tpe.asInstanceOf[TermRef])(using ctx.withSource(id.source)).withSpan(id.span)
                    except TypeError as ex: super.transform(id)
                else: super.transform(id)
            case (sel: Select):
                if needsIdent(sel.tpe):
                    ref(sel.tpe.asInstanceOf[TermRef])(using ctx.withSource(sel.source)).withSpan(sel.span)
                else: super.transform(sel)
            case (app: Apply): super.transform(app)
            case Block(stats, expr) as blk:
                val (tmap1, stats1) = transformDefs(stats)
                expr1 = tmap1.transform(expr)
                cpy.Block(blk)(stats1, expr1)
            case Literal(Constant(tpe: Type)) as lit: cpy.Literal(lit)(Constant(mapType(tpe)))
            case DefDef(name, paramss, tpt, _) as ddef:
                val (tmap1, paramss1) = transformAllParamss(paramss)
                res = cpy.DefDef(ddef)(name, paramss1, tmap1.transform(tpt), tmap1.transform(ddef.rhs))
                res.symbol.setParamssFromDefs(paramss1)
                res.symbol.transformAnnotations:
                    case (ann: BodyAnnotation): ann.derivedAnnotation(transform(ann.tree))
                    case ann: ann
                res
            case LambdaTypeTree(tparams, body) as tdef:
                val (tmap1, tparams1) = transformDefs(tparams)
                cpy.LambdaTypeTree(tdef)(tparams1, tmap1.transform(body))
            case (inlined: Inlined): transformInlined(inlined)
            case CaseDef(pat, guard, rhs) as cdef:
                tmap = withMappedSyms(patVars(pat))
                pat1 = tmap.transform(pat)
                guard1 = tmap.transform(guard)
                rhs1 = tmap.transform(rhs)
                cpy.CaseDef(cdef)(pat1, guard1, rhs1)
            case Labeled(bind, expr) as labeled:
                tmap = withMappedSyms(bind.symbol :: Nil)
                bind1 = tmap.transformSub(bind)
                expr1 = tmap.transform(expr)
                cpy.Labeled(labeled)(bind1, expr1)
            case tree1: super.transform(tree1)

    override open def transformStats(trees: List[Tree], exprOwner: Symbol)(using Context): List[Tree] =
        transformDefs(trees)._2

    open def transformDefs[TT <: Tree](trees: List[TT])(using Context): (TreeTypeMap, List[TT]) =
        tmap = withMappedSyms(localSyms(trees))
        (tmap, tmap.transformSub(trees))

    private def transformAllParamss(paramss: List[ParamClause]): (TreeTypeMap, List[ParamClause]) =
        match paramss:
        case params :: paramss1:
            val (tmap1, params1: ParamClause) =
                (params: @unchecked).matchWith:
                    case ValDefs(vparams): transformDefs(vparams)
                    case TypeDefs(tparams): transformDefs(tparams)
                .runtimeChecked
            val (tmap2, paramss2) = tmap1.transformAllParamss(paramss1)
            (tmap2, params1 :: paramss2)
        case nil: (self, paramss)

    open def apply[ThisTree <: Tree](tree: ThisTree): ThisTree = transform(tree).asInstanceOf[ThisTree]
    open def apply(annot: Annotation): Annotation = annot.derivedAnnotation(apply(annot.tree))

    open def withSubstitution(`from`: List[Symbol], to: List[Symbol]): TreeTypeMap =
        """ The current tree map composed with a substitution [from -> to]"""
        if (`from` `eq` to): self
        else:
            # assert that substitution stays idempotent, assuming its parts are
            # TODO: It might be better to cater for the asserted-away conditions, by
            # setting up a proper substitution abstraction with a compose operator that
            # guarantees idempotence. But this might be too inefficient in some cases.
            # We'll cross that bridge when we need to.
            assert(not `from`.exists(substTo `contains` _))
            assert(not to.exists(substFrom `contains` _))
            assert(not `from`.exists(newOwners `contains` _))
            assert(not to.exists(oldOwners `contains` _))
            copy(typeMap, treeMap, `from` ++ oldOwners, to ++ newOwners, `from` ++ substFrom, to ++ substTo)

    open def withMappedSyms(syms: List[Symbol]): TreeTypeMap =
        """ Apply `typeMap` and `ownerMap` to given symbols `syms`
            and return a treemap that contains the substitution
            between original and mapped symbols.
        """
        withMappedSyms(syms, mapSymbols(syms, self))

    open def withMappedSyms(syms: List[Symbol], mapped: List[Symbol]): TreeTypeMap =
        """ The tree map with the substitution between originals `syms`
            and mapped symbols `mapped`. Also goes into mapped classes
            and substitutes their declarations.
        """
        if syms `eq` mapped: self
        else:
            substMap = withSubstitution(syms, mapped)
            lazy val origCls = mapped.zip(syms).filter(_._1.isClass).toMap
            mapped.filter(_.isClass).foldLeft(substMap): (tmap, cls) =>
                origDcls = cls.info.decls.toList.filterNot(_.`is`(TypeParam))
                tmap0 = tmap.withSubstitution(origCls(cls).typeParams, cls.typeParams)
                mappedDcls = mapSymbols(origDcls, tmap0, mapAlways = True)
                tmap1 = tmap.withMappedSyms(origCls(cls).typeParams ::: origDcls, cls.typeParams ::: mappedDcls)
                # outer Symbols can reference nested ones in info,
                # so we remap that once again with the updated TreeTypeMap
                mapped.foreach(sym => sym.info := tmap1.mapType(sym.info))
                origDcls.lazyZip(mappedDcls).foreach(cls.asClass.replace)
                tmap1

    override open def toString =
        def showSyms(syms: List[Symbol]) = syms.map(sym => s"{sym}#{sym.id}").mkString(", ")
        s"TreeTypeMap(\n       |typeMap   = {typeMap}\n       |treeMap   = {treeMap}\n       |oldOwners = {showSyms(oldOwners)}\n       |newOwners = {showSyms(newOwners)}\n       |substFrom = {showSyms(substFrom)}\n       |substTo   = {showSyms(substTo)}".stripMargin
