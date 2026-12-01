# package dotty.tools
# package dotc
# package ast
from .core import *
from .Flags import *
from .Trees import *
from .Types import *
from .Contexts import *
from .Names import *
from .StdNames import *
from .NameOps import *
from .Symbols import *
from .Annotations import Annotation
from .NameKinds import ContextBoundParamName
from .typer import ConstFold
from .reporting import trace
from .config import Feature
from .util import SrcPos
from .Decorators import *
from .Constants import Constant
from scala.collection import mutable
from scala.annotation import tailrec

trait TreeInfo[T <: Untyped]:
    val self: Trees.Instance[T]
    private val _self_ : {self} = self
    open def unsplice(tree: Trees.Tree[T]): Trees.Tree[T] = tree

    open def isDeclarationOrTypeDef(tree: Tree): Boolean =
        match unsplice(tree):
        case DefDef(_, _, _, EmptyTree) | ValDef(_, _, EmptyTree) | TypeDef(_, _): True
        case _: False

    open def isOpAssign(tree: Tree): Boolean =
        match unsplice(tree):
        case Apply(fn, _ :: _):
            match unsplice(fn):
            case Select(_, name) if name.isOpAssignmentName: True
            case _: False
        case _: False

    open class MatchingArgs(params: List[Symbol], args: List[Tree])(using Context):
        open def foreach(f: (Symbol, Tree) => Unit): Boolean =
            def recur(params: List[Symbol], args: List[Tree]): Boolean =
                match params:
                case Nil: args.isEmpty
                case param :: params1:
                    if (param.info.isRepeatedParam):
                        for arg in args: f(param, arg)
                        True
                    else:
                        match args:
                        case Nil: False
                        case arg :: args1:
                            f(param, args.head)
                            recur(params1, args1)

            recur(params, args)

        open def zipped: List[(Symbol, Tree)] = map((_, _))

        open def map[R](f: (Symbol, Tree) => R): List[R] =
            b = List.newBuilder[R]
            foreach(b += f(_, _))
            b.result()

    open def methPart(tree: Tree): Tree =
        """ The method part of an application node, possibly enclosed in a block
            with only valdefs as statements. the reason for also considering blocks
            is that named arguments can transform a call into a block, e.g.
            ```
             <init>(b = foo, a = bar)
            ```
           is transformed to
            ```
             { val x$1 = foo
               val x$2 = bar
               <init>(x$2, x$1)
             }
            ```
        """
        match stripApply(tree):
        case TypeApply(fn, _): methPart(fn)
        case AppliedTypeTree(fn, _): methPart(fn)  # !!! should not be needed
        case Block(stats, expr): methPart(expr)
        case mp: mp

    open def stripApply(tree: Tree): Tree =
        """ If this is an application, its function part, stripping all
            Apply nodes (but leaving TypeApply nodes in). Otherwise the tree itself.
        """
        match unsplice(tree):
        case Apply(fn, _): stripApply(fn)
        case _: tree

    open def stripBlock(tree: Tree): Tree =
        """ If this is a block, its expression part"""
        match unsplice(tree):
        case Block(_, expr): stripBlock(expr)
        case Inlined(_, _, expr): stripBlock(expr)
        case _: tree

    open def stripInlined(tree: Tree): Tree =
        match unsplice(tree):
        case Inlined(_, _, expr): stripInlined(expr)
        case _: tree

    open def stripAnnotated(tree: Tree): Tree =
        match tree:
        case Annotated(arg, _): arg
        case _: tree

    open def stripTyped(tree: Tree): Tree =
        match unsplice(tree):
        case Typed(expr, _): stripTyped(expr)
        case _: tree

    open def stripNamedArg(tree: Tree) =
        match tree:
        case NamedArg(_, arg): arg
        case _: tree

    open def numArgs(tree: Tree): Int =
        """ The number of arguments in an application"""
        match unsplice(tree):
        case Apply(fn, args): numArgs(fn) + args.length
        case TypeApply(fn, _): numArgs(fn)
        case Block(_, expr): numArgs(expr)
        case _: 0

    open def typeArgss(tree: Tree): List[List[Tree]] =
        """ The type arguments of a possibly curried call"""
        @tailrec def loop(tree: Tree, argss: List[List[Tree]]): List[List[Tree]] =
            match tree:
            case TypeApply(fn, args): loop(fn, args :: argss)
            case Apply(fn, args): loop(fn, argss)
            case _: argss

        loop(tree, Nil)

    open def termArgss(tree: Tree): List[List[Tree]] =
        """ The term arguments of a possibly curried call"""
        @tailrec def loop(tree: Tree, argss: List[List[Tree]]): List[List[Tree]] =
            match tree:
            case Apply(fn, args): loop(fn, args :: argss)
            case TypeApply(fn, args): loop(fn, argss)
            case _: argss

        loop(tree, Nil)

    open def allTermArguments(tree: Tree): List[Tree] =
        """ All term arguments of an application in a single flattened list"""
        match unsplice(tree):
        case Apply(fn, args): allTermArguments(fn) ::: args
        case TypeApply(fn, args): allTermArguments(fn)
        case Block(Nil, expr): allTermArguments(expr)
        case _: Nil

    open def allArguments(tree: Tree): List[Tree] =
        """ All type and term arguments of an application in a single flattened list"""
        match unsplice(tree):
        case Apply(fn, args): allArguments(fn) ::: args
        case TypeApply(fn, args): allArguments(fn) ::: args
        case Block(Nil, expr): allArguments(expr)
        case _: Nil

    open def hasExplicitTypeArgs(tree: Tree): Boolean =
        """ Is tree explicitly parameterized with type arguments?"""
        match tree:
        case TypeApply(tycon, args):
            args.exists(arg => not arg.span.isZeroExtent and not tycon.span.contains(arg.span))
        case _: False

    open def isPath(tree: Tree): Boolean =
        """ Is tree a path?"""
        match unsplice(tree):
        case Ident(_) | This(_) | Super(_, _): True
        case Select(qual, _): isPath(qual)
        case _: False

    open def isSelfConstrCall(tree: Tree): Boolean =
        """ Is tree a self constructor call this(...)? I.e. a call to a constructor of the
            same object?
        """
        match methPart(tree):
        case Ident(nme.CONSTRUCTOR) | Select(This(_), nme.CONSTRUCTOR): True
        case _: False

    open def isSuperConstrCall(tree: Tree): Boolean =
        """ Is tree a super constructor call?"""
        match methPart(tree):
        case Select(Super(_, _), nme.CONSTRUCTOR): True
        case _: False

    open def isSuperSelection(tree: Tree): Boolean =
        match unsplice(tree):
        case Select(Super(_, _), _): True
        case _: False

    open def isSelfOrSuperConstrCall(tree: Tree): Boolean =
        match methPart(tree):
        case Ident(nme.CONSTRUCTOR) | Select(This(_), nme.CONSTRUCTOR) | Select(Super(_, _), nme.CONSTRUCTOR):
            True
        case _: False

    open def isBackquoted(tree: Tree): Boolean = tree.hasAttachment(Backquoted)
    """ Is tree a backquoted identifier or definition"""

    open def isVarPattern(pat: Tree): Boolean =
        """ Is tree a variable pattern?"""
        match unsplice(pat):
        case (x: Ident): x.name.isVarPattern and not isBackquoted(x)
        case _: False

    open def firstConstructor(stats: List[Tree]): Tree =
        """ The first constructor definition in `stats`"""
        match stats:
        case (meth: DefDef) :: _ if meth.name.isConstructorName: meth
        case stat :: stats: firstConstructor(stats)
        case nil: EmptyTree

    open def isRepeatedParamType(tpt: Tree)(using Context): Boolean =
        """ Is tpt a repeated parameter type of the form T* or => T*?"""
        match stripByNameType(tpt):
        case (tpt: TypeTree): tpt.typeOpt.isRepeatedParam
        case untpd.PostfixOp(_, Ident(tpnme.raw.STAR)): True  # before typing
        case AppliedTypeTree(Select(_, tpnme.REPEATED_PARAM_CLASS), _): True  # after typing
        case _: False

    open def isSpread(tree: Tree)(using Context): Boolean =
        """ Is this argument node of the form <expr> *, or is it a reference to
            such an argument ? The latter case can happen when an argument is lifted.
        """
        match unbind(tree):
        case Typed(Ident(nme.WILDCARD_STAR), _): True  # can appear in patterns
        case Typed(_, Ident(tpnme.WILDCARD_STAR)): True
        case Typed(_, tpt: TypeTree): tpt.typeOpt.isRepeatedParam
        case NamedArg(_, arg): isSpread(arg)
        case arg: arg.typeOpt.widen.isRepeatedParam

    open def endsInSpread(trees: List[Tree])(using Context): Boolean =
        """ Does this argument list end with a spread argument?"""
        trees.nonEmpty and isSpread(trees.last)

    open def isWildcardArg(tree: Tree): Boolean =
        """ Is the argument a wildcard argument of the form `_` or `x @ _`?"""
        match unbind(tree):
        case Ident(nme.WILDCARD): True
        case _: False

    open def isByNameType(tree: Tree)(using Context): Boolean =
        """ Is tree a type tree of the form `=> T` or (under pureFunctions) `{refs}-> T`?"""
        stripByNameType(tree) `ne` tree

    open def stripByNameType(tree: Tree)(using Context): Tree =
        """ Strip `=> T` to `T` and (under pureFunctions) `{refs}-> T` to `T`"""
        match unsplice(tree):
        case ByNameTypeTree(t1): t1
        case _: tree

    open def allParamSyms(ddef: DefDef)(using Context): List[Symbol] =
        """ All type and value parameter symbols of this DefDef"""
        ddef.paramss.flatten.map(_.symbol)

    open def hasNamedArg(args: List[Any]): Boolean = args `exists` isNamedArg
    """ Does this list contain a named argument tree?"""

    open val isNamedArg: Any => Boolean = (arg: Any) => arg.isInstanceOf[Trees.NamedArg[?]]

    open def isDefaultCase(cdef: CaseDef): Boolean =
        """ Is this pattern node a catch-all (wildcard or variable) pattern?"""
        match cdef:
        case CaseDef(pat, EmptyTree, _): isWildcardArg(pat)
        case _: False

    open def isAscribedToUnit(tree: Tree): Boolean =
        """ Expression was written `e: Unit` to quell warnings. Looks into adapted tree."""
        from .typer.Typer import AscribedToUnit
        tree.hasAttachment(AscribedToUnit) or:
            def loop(tree: Tree): Boolean =
                match tree:
                case Apply(fn, _): fn.hasAttachment(AscribedToUnit) or loop(fn)
                case TypeApply(fn, _): fn.hasAttachment(AscribedToUnit) or loop(fn)
                case Block(_, expr): expr.hasAttachment(AscribedToUnit) or loop(expr)
                case _: False

            loop(tree)

    open def catchesThrowable(cdef: CaseDef)(using Context): Boolean =
        """ Does this CaseDef catch Throwable?"""
        catchesAllOf(cdef, defn.ThrowableType)

    open def catchesAllOf(cdef: CaseDef, threshold: Type)(using Context): Boolean =
        """ Does this CaseDef catch everything of a certain Type?"""
        isDefaultCase(cdef) or cdef.guard.isEmpty and:
            match unbind(cdef.pat):
            case Typed(Ident(nme.WILDCARD), tpt): threshold <:< tpt.typeOpt
            case _: False

    open def isGuardedCase(cdef: CaseDef): Boolean = cdef.guard `ne` EmptyTree
    """ Is this case guarded?"""

    open def isUsingClause(params: ParamClause)(using Context): Boolean =
        """ Is this parameter list a using clause?"""
        match params:
        case ValDefs(vparam :: _):
            sym = vparam.symbol
            if sym.exists: sym.`is`(Given) else: vparam.mods.`is`(Given)
        case _: False

    open def isUsingOrTypeParamClause(params: ParamClause)(using Context): Boolean =
        match params:
        case TypeDefs(_): True
        case _: isUsingClause(params)

    open def isTypeParamClause(params: ParamClause)(using Context): Boolean =
        match params:
        case TypeDefs(_): True
        case _: False

    private val languageSubCategories = Set(nme.experimental, nme.deprecated)

    open def languageImport(path: Tree): Option[TermName] =
        """ If `path` looks like a language import, `Some(name)` where name
            is `experimental` if that sub-module is imported, and the empty
            term name otherwise.
        """
        match path:
        case Select(p1, name: TermName) if languageSubCategories.contains(name):
            match languageImport(p1):
            case Some(EmptyTermName): Some(name)
            case _: `None`
        case (p1: RefTree) if p1.name == nme.language:
            match p1.qualifier:
            case EmptyTree: Some(EmptyTermName)
            case (p2: RefTree) if p2.name == nme.scala or p2.name == nme.magic:
                match p2.qualifier:
                case EmptyTree: Some(EmptyTermName)
                case Ident(nme.ROOTPKG): Some(EmptyTermName)
                case _: `None`
            case _: `None`
        case _: `None`

    open def unbind(x: Tree): Tree =
        """ The underlying pattern ignoring any bindings"""
        match unsplice(x):
        case Bind(_, y): unbind(y)
        case y: y

    open def parentsKind(parents: List[Tree])(using Context): FlagSet =
        """  The largest subset of {NoInits, PureInterface} that a
             trait or class with these parents can have as flags.
        """
        match parents:
        case Nil: NoInitsInterface
        case Apply(_, _ :: _) :: _ | Block(_, _) :: _: EmptyFlags
        case _ :: parents1: parentsKind(parents1)

    open def forallResults(tree: Tree, p: Tree => Boolean): Boolean =
        """ Checks whether predicate `p` is true for all result parts of this expression,
            where we zoom into Ifs, Matches, Tries, Blocks, and Parens.
        """
        match tree:
        case If(_, thenp, elsep): forallResults(thenp, p) and forallResults(elsep, p)
        case Match(_, cases): cases.forall(c => forallResults(c.body, p))
        case Try(_, cases, finalizer):
            cases.forall(c => forallResults(c.body, p)) and (finalizer.isEmpty or forallResults(finalizer, p))
        case Block(_, expr): forallResults(expr, p)
        case untpd.Parens(expr): forallResults(expr, p)
        case _: p(tree)

    open def appliedCore(tree: Tree): Tree =
        """ The tree stripped of the possibly nested applications (term and type).
            The original tree if it's not an application.
        """
        match tree:
        case Apply(fn, _): appliedCore(fn)
        case TypeApply(fn, _): appliedCore(fn)
        case AppliedTypeTree(fn, _): appliedCore(fn)
        case tree: tree

    open def isThisTypeResult(tree: Tree)(using Context): Boolean =
        """ Is tree an application with result `this.type`?
            Accept `b.addOne(x)` and also `xs(i) += x`
            where the op is an assignment operator.
        """
        match appliedCore(tree):
        case Select(receiver, op) as fun:
            argss = termArgss(tree)
            match tree.tpe:
            case ThisType(tref): tref.symbol == receiver.symbol
            case (tref: TermRef):
                tref.symbol == receiver.symbol or argss.exists(_.exists(tref.symbol == _.symbol))
            case _:
                def checkSingle(sym: Symbol): Boolean =
                    (sym == receiver.symbol) or:
                        match receiver:
                        case Apply(_, _): op.isOpAssignmentName  # xs(i) += x
                        case _: receiver.symbol != NoSymbol and (receiver.symbol.isGetter or receiver.symbol.isField)  # xs.addOne(x) for var xs

                @tailrec def loop(mt: Type): Boolean =
                    match mt:
                    case (m: MethodType):
                        match m.resType:
                        case ThisType(tref): checkSingle(tref.symbol)
                        case (tref: TermRef): checkSingle(tref.symbol)
                        case restpe: loop(restpe)
                    case PolyType(_, restpe): loop(restpe)
                    case _: False

                fun.symbol != NoSymbol and loop(fun.symbol.info)
        case fun:
            match tree.tpe:
            case (tref: TermRef) if fun.symbol.`is`(ExtensionMethod):
                #[ ext(b)(x): b.type ]# termArgss(tree).exists(_.exists(tref.symbol == _.symbol))
            case tpe: tpe.isInstanceOf[ThisType]

    object WitnessNamesAnnot:
        """ Under x.modularity: Extractor for `annotation.internal.WitnessNames(name_1, ..., name_n)`
            represented as an untyped or typed tree.
        """
        def apply(names: List[TermName])(using Context): untpd.Tree =
            untpd.TypedSplice:
                tpd.New(
                    defn.WitnessNamesAnnot.typeRef,
                    tpd.SeqLiteral(names.map(n => tpd.Literal(Constant(n.toString))), tpd.TypeTree(defn.StringType)) :: Nil
                )

        def unapply(tree: Tree)(using Context): Option[List[TermName]] =
            match unsplice(tree):
            case Apply(Select(New(tpt: tpd.TypeTree), nme.CONSTRUCTOR), SeqLiteral(elems, _) :: Nil):
                match tpt.tpe:
                case (tp: TypeRef) if tp.name == tpnme.WitnessNames and tp.symbol == defn.WitnessNamesAnnot:
                    Some:
                        elems.map:
                            case Literal(Constant(str: String)): ContextBoundParamName.unmangle(str.toTermName.asSimpleName)
                case _: `None`
            case _: `None`
    end WitnessNamesAnnot

    object JavaRecordFieldsAnnot:
        """ Constructor and extractor for `annotation.internal.JavaRecordFields(isVararg, name_1, ..., name_n)`
            represented as an untyped or typed tree.
        """
        def tpdTree(isVararg: Boolean, names: List[String])(using Context): tpd.Tree =
            tpd.New(
                defn.JavaRecordFieldsAnnot.typeRef,
                List(tpd.Literal(Constant(isVararg)), tpd.SeqLiteral(names.map(n => tpd.Literal(Constant(n))), tpd.TypeTree(defn.StringType)))
            )

        def apply(isVararg: Boolean, names: List[String])(using Context): untpd.Tree =
            untpd.TypedSplice(tpdTree(isVararg, names))

        def unapply(tree: Tree)(using Context): Option[(Boolean, List[TermName])] =
            match unsplice(tree):
            case Apply(Select(New(tpt: tpd.TypeTree), nme.CONSTRUCTOR), Literal(Constant(isVararg: Boolean)) :: SeqLiteral(elems, _) :: Nil) if tpt.tpe.classSymbol == defn.JavaRecordFieldsAnnot:
                names =
                    elems.map:
                        case Literal(Constant(str: String)): str.toTermName

                Some((isVararg, names))
            case _: `None`
    end JavaRecordFieldsAnnot

trait UntypedTreeInfo extends TreeInfo[Untyped]:
    val self: Trees.Instance[Untyped]
    private val _self_ : {self} = self
    from .untpd import *

    override open def unsplice(tree: Tree): Tree =
        """ The underlying tree when stripping any TypedSplice or Parens nodes"""
        match tree:
        case TypedSplice(tree1): tree1
        case Parens(tree1): unsplice(tree1)
        case _: tree

    open def refersTo(arg: Tree, param: ValDef)(using Context): Boolean =
        """ Does `arg` refer to param, either directly or after stripping a spread?"""
        match arg:
        case Ident(name): name == param.name
        case Typed(arg1, _) if isSpread(arg): refersTo(arg1, param)
        case _: False

    open def functionWithUnknownParamType(tree: Tree): Option[Tree] =
        match tree:
        case Function(args, _):
            if:
                args.exists:
                    case ValDef(_, tpt, _): tpt.isEmpty
                    case _: False
            : Some(tree)
            else: `None`
        case Match(EmptyTree, _): Some(tree)
        case Block(Nil, expr): functionWithUnknownParamType(expr)
        case NamedArg(_, expr): functionWithUnknownParamType(expr)
        case _: `None`

    open def isFunctionWithUnknownParamType(tree: Tree): Boolean =
        functionWithUnknownParamType(tree).isDefined

    open def isFunction(tree: Tree): Boolean =
        match tree:
        case Function(_, _) | Match(EmptyTree, _): True
        case Block(Nil, expr): isFunction(expr)
        case _: False

    open def isContextualClosure(tree: Tree)(using Context): Boolean =
        """ Is `tree` an context function or closure, possibly nested in a block?"""
        match unsplice(tree):
        case (tree: FunctionWithMods): tree.mods.`is`(Given)
        case Function((param: untpd.ValDef) :: _, _): param.mods.`is`(Given)
        case Closure(_, meth, _): True
        case Block(Nil, expr): isContextualClosure(expr)
        case Block(DefDef(nme.ANON_FUN, params :: _, _, _) :: Nil, cl: Closure): isUsingClause(params)
        case _: False

    open def isConsumeAnnot(tree: Tree)(using Context): Boolean =
        match unsplice(tree):
        case Apply(Select(New(Select(Select(Select(Select(Ident(nme.ROOTPKG), nme.scala), nme.caps), nme.internal), tpnme.consume)), _), _):
            True
        case _: False

    private def defKind(tree: Tree)(using Context): FlagSet =
        """  The largest subset of {NoInits, PureInterface} that a
             trait or class enclosing this statement can have as flags.
        """
        match unsplice(tree):
        case EmptyTree | (_: Import): NoInitsInterface
        case (tree: TypeDef):
            if tree.isClassDef: if Feature.shouldBehaveAsScala2: EmptyFlags else: NoInits else: NoInitsInterface
        case (tree: DefDef):
            if:
                tree.unforcedRhs == EmptyTree and tree.paramss.forall:
                    case ValDefs(vparams): vparams.forall(_.rhs.isEmpty)
                    case _: True
            : NoInitsInterface
            else if Feature.shouldBehaveAsScala2: EmptyFlags
            else: NoInits
        case (tree: ValDef): if (tree.unforcedRhs == EmptyTree): NoInitsInterface else: EmptyFlags
        case _: EmptyFlags

    open def bodyKind(body: List[Tree])(using Context): FlagSet =
        """  The largest subset of {NoInits, PureInterface} that a
             trait or class with this body can have as flags.
        """
        body.foldLeft(NoInitsInterface)((fs, stat) => fs & defKind(stat))

    open def hasDerivedTree(tree: Tree)(using Context): Boolean =
        """ Is `tree` a DerivedTypeTree, possibly followed by type arguments?"""
        match tree:
        case (tree: DerivedTypeTree): True
        case AppliedTypeTree(tpt, _): hasDerivedTree(tpt)
        case _: False

    type VarInfo = (NameTree, Tree)
    """ Info of a variable in a pattern: The named tree and its type"""

    object IdPattern:
        """ An extractor for trees of the form `id` or `id: T` or `_: T` (but not `_`)"""
        def unapply(tree: Tree)(using Context): Option[VarInfo] =
            match tree:
            case (id: Ident) if id.name != nme.WILDCARD: Some((id, TypeTree()))
            case Typed(id: Ident, tpt): Some((id, tpt))
            case _: `None`

    object TuplePattern:
        """ An extractor for trees of the form `(...)` or `(...): T`."""
        def unapply(tree: Tree)(using Context): Option[(List[Tree], Tree)] =
            match tree:
            case Tuple(elems): Some((elems, TypeTree()))
            case Typed(Tuple(elems), tpt): Some((elems, tpt))
            case _: `None`

    object ImpureByNameTypeTree:
        """ Under pureFunctions: A builder and extractor for `=> T`, which is an alias for `->{any} T`.
            Only trees of the form `=> T` are matched; trees written directly as `->{any} T`
            are ignored by the extractor.
        """
        def apply(tp: Tree)(using Context): untpd.ByNameTypeTree =
            untpd.ByNameTypeTree:
                untpd.CapturesAndResult(untpd.captureRoot.withSpan(tp.span.startPos) :: Nil, tp)

        def unapply(tp: Tree)(using Context): Option[Tree] =
            match tp:
            case untpd.ByNameTypeTree(untpd.CapturesAndResult(Select(_, nme.any) :: Nil as id, result)) if id.span == result.span.startPos:
                Some(result)
            case _: `None`
    end ImpureByNameTypeTree

    open def flagSourcePos(mdef: DefTree, flag: FlagSet): SrcPos =
        """ The position of the modifier associated with given flag in this definition."""
        mdef.mods.mods.find(_.flags == flag).getOrElse(mdef).srcPos

trait TypedTreeInfo extends TreeInfo[Type]:
    val self: Trees.Instance[Type]
    private val _self_ : {self} = self
    from .TreeInfo import *
    from .tpd import *

    open def statPurity(tree: Tree)(using Context): PurityLevel =
        """ The purity level of this statement.
            @return   Pure        if statement has no side effects
                      Idempotent  if running the statement a second time has no side effects
                      Impure      otherwise
        """
        match unsplice(tree):
        case EmptyTree | TypeDef(_, _) | Import(_, _) | DefDef(_, _, _, _): Pure
        case ValDef(_, _, _) as vdef:
            if vdef.symbol.flags.`is`(Mutable): Impure else: exprPurity(vdef.rhs) `min` Pure
        case _: Impure
        # TODO: It seem like this should be exprPurity(tree)
        # But if we do that the repl/vars test break. Need to figure out why that's the case.

    open def exprPurity(tree: Tree)(using Context): PurityLevel =
        """ The purity level of this expression. See docs for PurityLevel for what that means

            Note that purity and idempotency are treated differently.
            References to modules and lazy vals are impure (side-effecting) both because
            side-effecting code may be executed and because the first reference
            takes a different code path than all to follow; but they are idempotent
            because running the expression a second time gives the cached result.
        """
        match unsplice(tree):
        case EmptyTree | This(_) | Super(_, _) | Literal(_): PurePath
        case Ident(_): refPurity(tree)
        case Select(qual, _):
            if (tree.symbol.`is`(Erased)): Pure else: refPurity(tree) `min` exprPurity(qual)
        case New(_) | Closure(_, _, _): Pure
        case TypeApply(fn, _):
            sym = fn.symbol
            if tree.tpe.isInstanceOf[MethodOrPoly]: exprPurity(fn)
            else if sym == defn.QuotedTypeModule_of or sym == defn.Predef_classOf or sym == defn.Compiletime_erasedValue and tree.tpe.dealias.isInstanceOf[ConstantType] or defn.capsErasedValueMethods.contains(sym):
                Pure
            else: Impure
        case Apply(fn, args):
            factorPurity = minOf(exprPurity(fn), args.map(exprPurity))
            if tree.tpe.isInstanceOf[MethodOrPoly]: #[ no evaluation ]# factorPurity `min` Pure
            else if isPureApply(tree, fn): factorPurity `min` Pure
            else if fn.symbol.isStableMember #[ && fn.symbol.is(Lazy) ]#: factorPurity `min` Idempotent
            else: Impure
        case Typed(expr, _): exprPurity(expr)
        case Block(stats, expr): minOf(exprPurity(expr), stats.map(statPurity))
        case Inlined(_, bindings, expr): minOf(exprPurity(expr), bindings.map(statPurity))
        case NamedArg(_, expr): exprPurity(expr)
        case Assign(v, rhs): exprPurity(v) `min` exprPurity(rhs)
        case _: Impure

    private def minOf(l0: PurityLevel, ls: List[PurityLevel]) = ls.foldLeft(l0)(_ `min` _)

    open def isPurePath(tree: Tree)(using Context): Boolean =
        match tree.tpe:
        case (tpe: ConstantType): exprPurity(tree) >= Pure
        case _: exprPurity(tree) == PurePath

    open def isPureExpr(tree: Tree)(using Context): Boolean = exprPurity(tree) >= Pure

    open def isIdempotentPath(tree: Tree)(using Context): Boolean =
        match tree.tpe:
        case (tpe: ConstantType): exprPurity(tree) >= Idempotent
        case _: exprPurity(tree) >= IdempotentPath

    open def isIdempotentExpr(tree: Tree)(using Context): Boolean = exprPurity(tree) >= Idempotent
    open def isPureBinding(tree: Tree)(using Context): Boolean = statPurity(tree) >= Pure

    open def isPureSyntheticCaseApply(sym: Symbol)(using Context): Boolean =
        sym.isAllOf(SyntheticMethod) and sym.name == nme.apply and sym.owner.`is`(Module) and:
            cls = sym.owner.companionClass
            cls.`is`(Case) and cls.isNoInitsRealClass

    open def isKnownPureOp(sym: Symbol)(using Context): Boolean =
        """ True for operations known not to observe their arguments, such as primitive arithmetic."""
        sym.owner.isPrimitiveValueClass or sym.owner == defn.StringClass or defn.pureMethods.contains(sym)

    open def isPureApply(tree: Tree, fn: Tree)(using Context): Boolean =  # A constant expression with pure arguments is pure.  # constructors of no-inits classes are stable
        """ Is the application `tree` with function part `fn` known to be pure?
            Function value and arguments can still be impure.
        """
        tree.tpe.isInstanceOf[ConstantType] and tree.symbol != NoSymbol and isKnownPureOp(tree.symbol) or fn.symbol.isStableMember and fn.symbol.isConstructor
        or isPureSyntheticCaseApply(fn.symbol)

    open def refPurity(tree: Tree)(using Context): PurityLevel =
        """ The purity level of this reference.
            @return
              PurePath        if reference is (nonlazy and stable)
                              or to a parameterized function
                              or its type is a constant type
              IdempotentPath  if reference is lazy and stable
              Impure          otherwise
        """
        sym = tree.symbol
        if (not tree.hasType): Impure
        else if not tree.tpe.widen.isParameterless: PurePath
        else if sym.`is`(Erased): PurePath
        else if tree.tpe.isInstanceOf[ConstantType]: PurePath
        else if (not sym.isStableMember): Impure
        else if (sym.`is`(Module)):
            if sym.moduleClass.isNoInitsRealClass or sym.`is`(Package) or sym.moduleClass.isJavaStaticsClass:
                PurePath
            else: IdempotentPath
        else if (sym.`is`(Lazy)): IdempotentPath
        else if sym.isAllOf(InlineParam): Impure
        else: PurePath

    open def isPureRef(tree: Tree)(using Context): Boolean = refPurity(tree) == PurePath
    open def isIdempotentRef(tree: Tree)(using Context): Boolean = refPurity(tree) >= IdempotentPath

    open def constToLiteral(tree: Tree)(using Context): Tree =
        """ (1) If `tree` is a constant expression, its value as a Literal,
            or `tree` itself otherwise.

            Note: Demanding idempotency instead of purity in literalize is strictly speaking too loose.
            Example

              object O { final val x = 42; println("43") }
              O.x

            Strictly speaking we can't replace `O.x` with `42`.  But this would make
            most expressions non-constant. Maybe we can change the spec to accept this
            kind of eliding behavior. Or else enforce true purity in the compiler.
            The choice will be affected by what we will do with `inline` and with
            Singleton type bounds (see SIP 23). Presumably

               object O1 { val x: Singleton = 42; println("43") }
               object O2 { inline val x = 42; println("43") }

            should behave differently.

               O1.x  should have the same effect as   { println("43"); 42 }

            whereas

               O2.x = 42

            Revisit this issue once we have standardized on `inline`. Then we can demand
            purity of the prefix unless the selection goes to a inline val.

            Note: This method should be applied to all term tree nodes that are not literals,
                  that can be idempotent, and that can have constant types. So far, only nodes
                  of the following classes qualify:

                  Ident
                  Select
                  TypeApply

            (2) A primitive unary operator expression `pre.op` where `op` is one of `+`, `-`, `~`, `!`
            that has a constant type `ConstantType(v)` but that is not a constant expression
            (i.e. `pre` has side-effects) is translated to

               { pre; v }

            (3) An expression `pre.getClass[..]()` that has a constant type `ConstantType(v)` but where
            `pre` has side-effects is translated to:

               { pre; v }

            This avoids the situation where we have a Select node that does not have a symbol.
        """
        assert(not tree.isType)
        tree1 = ConstFold(tree)
        match tree1.tpe.widenTermRefExpr.dealias.normalized:
        case ConstantType(Constant(_: Type)) if tree.isInstanceOf[Block]:
            # We can't rewrite `{ class A; classOf[A] }` to `classOf[A]`, so we leave
            # blocks returning a class literal alone, even if they're idempotent.
            tree1
        case ConstantType(value):
            def dropOp(t: Tree): Tree =
                match t:
                case Select(pre, _) if t.tpe.isInstanceOf[ConstantType]:
                    # it's a primitive unary operator
                    pre
                case Apply(TypeApply(Select(pre, nme.getClass_), _), Nil): pre
                case _: tree1

            countsAsPure = if dropOp(tree1).symbol.isInlineVal: isIdempotentExpr(tree1) else: isPureExpr(tree1)
            if countsAsPure: Literal(value).withSpan(tree.span)
            else:
                pre = dropOp(tree1)
                if pre `eq` tree1: tree1
                else:
                    # it's a primitive unary operator or getClass call;
                    # Simplify `pre.op` to `{ pre; v }` where `v` is the value of `pre.op`
                    Block(pre :: Nil, Literal(value)).withSpan(tree.span)
        case _: tree1

    open def isExtMethodApply(tree: Tree)(using Context): Boolean =
        match methPart(tree):
        case Inlined(call, _, _): isExtMethodApply(call)
        case Select(qual, nme.apply) as tree: tree.symbol.`is`(ExtensionMethod) or isExtMethodApply(qual)
        case tree: tree.symbol.`is`(ExtensionMethod)

    open def isSpuriousApply(fn: Tree, args: List[Trees.Tree[?]])(using Context): Boolean =
        """ Is `fn()` as spurious type application? This is the case if `fn` is a parameterless function,
            the list of arguents `args` is empty, and `fn` overrides a Java method (which would
            be a zero-parameter method). We accept such applications when unpickling and when
            retyping during inlining.
        """
        fn.tpe.widenSingleton.isInstanceOf[ExprType] and args.isEmpty
        and fn.symbol.allOverriddenSymbols.exists(sym => sym.`is`(JavaDefined) or sym.owner == defn.AnyClass)
    # include Any_toString and Any_hashCode

    open def mayBeVarGetter(sym: Symbol)(using Context): Boolean =
        """ Is symbol potentially a getter of a mutable variable?"""
        def maybeGetterType(tpe: Type): Boolean =
            match tpe:
            case (_: ExprType): True
            case (tpe: MethodType): tpe.isImplicitMethod
            case (tpe: PolyType): maybeGetterType(tpe.resultType)
            case _: False

        sym.owner.isClass and not sym.isStableMember and maybeGetterType(sym.info)

    open def isVariableOrGetter(tree: Tree)(using Context): Boolean =
        """ Is tree a reference to a mutable variable, or to a potential getter
            that has a setter in the same class?
        """
        def sym = tree.symbol
        def isVar = sym.isMutableVarOrAccessor
        def isGetter = mayBeVarGetter(sym) and sym.owner.info.member(sym.name.asTermName.setterName).exists
        match unsplice(tree):
        case Ident(_): isVar
        case Select(_, _): isVar or isGetter
        case Apply(_, _):
            match methPart(tree):
            case Select(qual, nme.apply): qual.tpe.member(nme.update).exists
            case _: False
        case _: False

    open def isSelf(tree: Tree, enclClass: Symbol)(using Context): Boolean =
        """ Is tree a `this` node which belongs to `enclClass`?"""
        match unsplice(tree):
        case This(_): tree.symbol == enclClass
        case _: False

    open def stripCast(tree: Tree)(using Context): Tree =
        """ Strips layers of `.asInstanceOf[T]` / `_.$asInstanceOf[T]()` from an expression"""
        def isCast(sel: Tree) = sel.symbol.isTypeCast
        match unsplice(tree):
        case TypeApply(Select(inner, _) as sel, _) if isCast(sel): stripCast(inner)
        case Apply(TypeApply(Select(inner, _) as sel, _), Nil) if isCast(sel): stripCast(inner)
        case t: t

    open def allArgss(tree: Tree): List[List[Tree]] =
        """ The type and term arguments of a possibly curried call, in the order they are given"""
        @tailrec def loop(tree: Tree, argss: List[List[Tree]]): List[List[Tree]] =
            match tree:
            case (tree: GenericApply): loop(tree.fun, tree.args :: argss)
            case _: argss

        loop(tree, Nil)

    open def funPart(tree: Tree): Tree =
        """ The function part of a possibly curried call. Unlike `methPart` this one does
            not decompose blocks
        """
        match tree:
        case (tree: GenericApply): funPart(tree.fun)
        case tree: tree

    open def decomposeTemplateBody(body: List[Tree])(using Context): (List[Tree], List[Tree]) =
        """ Decompose a template body into parameters and other statements"""
        body.partition:
            case (stat: TypeDef): stat.symbol.`is`(Flags.Param)
            case (stat: ValOrDefDef): stat.symbol.`is`(Flags.ParamAccessor) and not stat.symbol.isSetter
            case _: False

    object closure:
        """ An extractor for closures, possibly typed, and possibly including the
            definition of the anonymous def.
        """
        def unapply(tree: Tree)(using Context): Option[(List[Tree], Tree, Tree)] =
            match tree:
            case Block((meth: DefDef) :: Nil, closure: Closure) if meth.symbol == closure.meth.symbol:
                unapply(closure)
            case Block(Nil, expr): unapply(expr)
            case Closure(env, meth, tpt): Some(env, meth, tpt)
            case Typed(expr, _): unapply(expr)
            case _: `None`

    object blockEndingInClosure:
        """ An extractor for a closure or a block ending in one. This was
            previously `closure` before that one was tightened.
        """
        def unapply(tree: Tree)(using Context): Option[(List[Tree], Tree, Tree)] =
            match tree:
            case Block(_, expr): unapply(expr)
            case _: closure.unapply(tree)

    object closureDef:
        """ An extractor for def of a closure contained the block of the closure."""
        def unapply(tree: Tree)(using Context): Option[DefDef] =
            match tree:
            case Block((meth: DefDef) :: Nil, closure: Closure) if meth.symbol == closure.meth.symbol:
                Some(meth)
            case Block(Nil, expr): unapply(expr)
            case _: `None`

    object possiblyTypedClosureDef:
        """ An extractor for the method of a closure contained the block of the closure,
            possibly with type ascriptions.
        """
        def unapply(tree: Tree)(using Context): Option[DefDef] =
            match tree:
            case Typed(expr, _): unapply(expr)
            case _: closureDef.unapply(tree)

    open def closureBody(tree: Tree)(using Context): Tree =
        """ If tree is a closure, its body, otherwise tree itself"""
        match tree:
        case closureDef(meth): meth.rhs
        case _: tree

    open def isEtaExpansion(mdef: DefDef)(using Context): Boolean =
        """ Is `mdef` an eta-expansion of a method reference? To recognize this, we use
            the following criterion: A method definition is an eta expansion, if
            it contains at least one term paramter, the parameter has a zero extent span,
            and the right hand side is either an application or a closure with'
            an anonymous method that's itself characterized as an eta expansion.
        """
        not rhsOfEtaExpansion(mdef).isEmpty

    open def rhsOfEtaExpansion(mdef: DefDef)(using Context): Tree =
        match mdef.paramss:
        case (param :: _) :: _ if param.asInstanceOf[Tree].span.isZeroExtent:
            match mdef.rhs:
            case (rhs: Apply): rhs
            case closureDef(mdef1): rhsOfEtaExpansion(mdef1)
            case _: EmptyTree
        case _: EmptyTree

    open def patVars(tree: Tree)(using Context): List[Symbol] =
        """ The variables defined by a pattern, in reverse order of their appearance."""
        acc =
            new TreeAccumulator[List[Symbol]]:
                private val outer: {self} = self

                def apply(syms: List[Symbol], tree: Tree)(using Context) =
                    match tree:
                    case Bind(_, body): apply(tree.symbol :: syms, body)
                    case Annotated(tree, Ident(tpnme.BOUNDTYPE_ANNOT) as id): apply(id.symbol :: syms, tree)
                    case QuotePattern(bindings, body, _): quotePatVars(bindings.map(_.symbol) ::: syms, body)
                    case _: foldOver(syms, tree)

                private object quotePatVars extends TreeAccumulator[List[Symbol]]:
                    def apply(syms: List[Symbol], tree: Tree)(using Context) =
                        match tree:
                        case SplicePattern(pat, _, _): outer.apply(syms, pat)
                        case _: foldOver(syms, tree)

        acc(Nil, tree)

    open def isCatchCase(cdef: CaseDef)(using Context): Boolean =
        """ Is this pattern node a catch-all or type-test pattern?"""
        match cdef:
        case CaseDef(Typed(Ident(nme.WILDCARD), tpt), EmptyTree, _): isSimpleThrowable(tpt.tpe)
        case CaseDef(Bind(_, Typed(Ident(nme.WILDCARD), tpt)), EmptyTree, _): isSimpleThrowable(tpt.tpe)
        case _: isDefaultCase(cdef)

    private def isSimpleThrowable(tp: Type)(using Context): Boolean =
        match tp:
        case TypeRef(pre, _) as tp:
            (pre == NoPrefix or pre.typeSymbol.isStatic) and tp.symbol.derivesFrom(defn.ThrowableClass)
            and not tp.symbol.`is`(Trait)
        case _: False

    open def localSyms(stats: List[Tree])(using Context): List[Symbol] =
        """ The symbols defined locally in a statement list"""
        if stats.isEmpty: Nil
        else:
            locals = new mutable.ListBuffer[Symbol]
            for stat in stats:
                if stat.isDef:
                    sym = stat.symbol
                    if sym.exists: locals += sym
            locals.toList

    open def definedSym(tree: Tree)(using Context): Symbol =
        """ If `tree` is a DefTree, the symbol defined by it, otherwise NoSymbol"""
        if (tree.isDef): tree.symbol else: NoSymbol

    open def defPath(sym: Symbol, root: Tree)(using Context): List[Tree] =
        """ Going from child to parent, the path of tree nodes that starts
            with a definition of symbol `sym` and ends with `root`, or Nil
            if no such path exists.
            Pre: `sym` must have a position.
        """
        trace.onDebug(s"defpath({sym} with position {sym.span}, {root.show})"):
            require(sym.span.exists, sym)

            object accum extends TreeAccumulator[List[Tree]]:
                def apply(x: List[Tree], tree: Tree)(using Context): List[Tree] =
                    if (tree.span.contains(sym.span)):
                        if (definedSym(tree) == sym): tree :: x
                        else:
                            x1 = foldOver(x, tree)
                            if (x1 `ne` x): tree :: x1 else: x1
                    else: x

            accum(Nil, root)

    open def topLevelClasses(tree: Tree)(using Context): List[ClassSymbol] =
        """ The top level classes in this tree, including only those module classes that
            are not a linked class of some other class in the result.
        """
        match tree:
        case PackageDef(_, stats): stats.flatMap(topLevelClasses)
        case (tdef: TypeDef) if tdef.symbol.isClass: tdef.symbol.asClass :: Nil
        case _: Nil

    open def sliceTopLevel(tree: Tree, cls: ClassSymbol)(using Context): List[Tree] =
        """ The tree containing only the top-level classes and objects matching either `cls` or its companion object"""
        match tree:
        case PackageDef(pid, stats):
            slicedStats = stats.flatMap(sliceTopLevel(_, cls))
            isEffectivelyEmpty = slicedStats.forall(_.isInstanceOf[Import])
            if isEffectivelyEmpty: Nil else: cpy.PackageDef(tree)(pid, slicedStats) :: Nil
        case (tdef: TypeDef):
            sym = tdef.symbol
            assert(sym.isClass or ctx.tolerateErrorsForBestEffort)
            if (cls == sym or cls == sym.linkedClass): tdef :: Nil else: Nil
        case (vdef: ValDef):
            sym = vdef.symbol
            assert(sym.`is`(Module) or ctx.tolerateErrorsForBestEffort)
            if (cls == sym.companionClass or cls == sym.moduleClass): vdef :: Nil else: Nil
        case tree: tree :: Nil

    open def definingStats(sym: Symbol)(using Context): List[Tree] =
        """ The statement sequence that contains a definition of `sym`, or Nil
            if none was found.
            For a tree to be found, The symbol must have a position and its definition
            tree must be reachable from come tree stored in an enclosing context.
        """
        if (not sym.span.exists or (ctx `eq` NoContext) or (ctx.compilationUnit `eq` NoCompilationUnit)):
            Nil
        else:
            match defPath(sym, ctx.compilationUnit.tpdTree):
            case defn :: encl :: _:
                def verify(stats: List[Tree]) = if (stats `exists` (definedSym(_) == sym)): stats else: Nil
                match encl:
                case Block(stats, _): verify(stats)
                case (encl: Template): verify(encl.body)
                case PackageDef(_, stats): verify(stats)
                case _: Nil
            case nil: Nil

    open def tupleArgs(tree: Tree)(using Context): List[Tree] =
        """ If `tree` is an instance of `TupleN[...](e1, ..., eN)`, the arguments `e1, ..., eN`
            otherwise the empty list.
        """
        match tree:
        case Block(Nil, expr): tupleArgs(expr)
        case Inlined(_, Nil, expr): tupleArgs(expr)
        case Apply(fn: NameTree, args) if fn.name == nme.apply and fn.symbol.owner.`is`(Module) and defn.isTupleClass(fn.symbol.owner.companionClass):
            args
        case _: Nil

    open def qualifier(tree: Tree)(using Context): Tree =
        """ The qualifier part of a Select or Ident.
            For an Ident, this is the `This` of the current class.
        """
        match tree:
        case Select(qual, _): qual
        case (tree: Ident): desugarIdentPrefix(tree)
        case _: This(ctx.owner.enclosingClass.asClass)

    open def isStructuralTermSelectOrApply(tree: Tree)(using Context): Boolean =
        """ Is this a (potentially applied) selection of a member of a structural type
            that is not a member of an underlying class or trait?
        """
        def isStructuralTermSelect(tree: Select) =
            def hasRefinement(qualtpe: Type): Boolean =
                match qualtpe.dealias:
                case defn.FunctionTypeOfMethod(_): False
                case (tp: MatchType): hasRefinement(tp.tryNormalize)
                case RefinedType(parent, rname, rinfo): rname == tree.name or hasRefinement(parent)
                case (tp: TypeProxy): hasRefinement(tp.superType)
                case (tp: AndType): hasRefinement(tp.tp1) or hasRefinement(tp.tp2)
                case (tp: OrType): hasRefinement(tp.tp1) or hasRefinement(tp.tp2)
                case _: False

            def isDynamicMethod(name: Name): Boolean =
                name == nme.applyDynamic or name == nme.selectDynamic or name == nme.updateDynamic
                or name == nme.applyDynamicNamed

            not tree.symbol.exists and tree.isTerm and not isDynamicMethod(tree.name)  # Don't treat dynamic method calls as structural (prevents infinite recursion)
            and hasRefinement(tree.qualifier.tpe)

        match funPart(tree):
        case (tree: Select): isStructuralTermSelect(tree)
        case _: False

    def splitAtSuper(constrStats: List[Tree])(using ctx: Context): (List[Tree], List[Tree]) =
        """ Return a pair consisting of (supercall, rest)

            - supercall: the superclass call, excluding trait constr calls

            The supercall is always the first statement (if it exists)
        """
        match constrStats.toList:
        case (sc: Apply) :: rest if sc.symbol.isConstructor: (sc :: Nil, rest)
        case (Block(_, sc: Apply) as block) :: rest if sc.symbol.isConstructor: (block :: Nil, rest)
        case stats: (Nil, stats)

    extension (t1: Tree):
        open def ===(t2: Tree)(using Context): Boolean =
            """ Structural tree comparison (since == on trees is reference equality).
                For the moment, only Ident, Select, Literal, Apply and TypeApply are supported
            """
            match (t1, t2):
            case (t1: Ident, t2: Ident): t1.symbol == t2.symbol
            case (Select(q1, _) as t1, Select(q2, _) as t2): t1.symbol == t2.symbol and q1 === q2
            case (Literal(c1), Literal(c2)): c1 == c2
            case (Apply(f1, as1), Apply(f2, as2)): f1 === f2 and as1.corresponds(as2)(_ === _)
            case (TypeApply(f1, ts1), TypeApply(f2, ts2)): f1 === f2 and ts1.tpes.corresponds(ts2.tpes)(_ =:= _)
            case _: False

        open def hash(using Context): Int =
            """ Structural tree comparison (since == on trees is reference equality).
                For the moment, only Ident, Select, Literal, Apply and TypeApply are supported
            """
            t1.getClass.hashCode * 37 + t1.matchWith:
                case (t1: Ident): t1.symbol.hashCode
                case Select(q1, _) as t1: t1.symbol.hashCode * 41 + q1.hash
                case Literal(c1): c1.hashCode
                case Apply(f1, as1): as1.foldLeft(f1.hash)((h, arg) => h * 41 + arg.hash)
                case TypeApply(f1, ts1): ts1.foldLeft(f1.hash)((h, arg) => h * 41 + arg.tpe.hash)
                case _: t1.hashCode

    open def assertAllPositioned(tree: Tree)(using Context): Unit =
        tree.foreachSubTree:
            case (t: WithoutTypeOrPos[_]): ()
            case t: assert(t.span.exists, i"{t}")

    object QuotedTypeOf:
        def unapply(tree: tpd.Apply)(using Context): Option[tpd.Tree] =
            """ Extracts the content of a quoted tree.
                The result can be the contents of a term or type quote, which
                will return a term or type tree respectively.
            """
            if tree.symbol == defn.QuotedTypeModule_of:
                # quoted.Type.of[<body>](quotes)
                val TypeApply(_, body :: _) = (tree.fun: @unchecked)
                Some(body)
            else: `None`

    object SplicedType:
        """ Extractors for type splices"""
        def unapply(tree: tpd.Select)(using Context): Option[tpd.Tree] =
            """ Extracts the content of a spliced type tree.
                The result can be the contents of a type splice, which
                will return a type tree.
            """
            if tree.symbol.isTypeSplice: Some(tree.qualifier) else: `None`

    extension (tree: tpd.Quote):
        open def bodyType(using Context): Type =
            """ Type of the quoted expression as seen from outside the quote"""
            quoteType = tree.tpe  # `Quotes ?=> Expr[T]` or `Quotes ?=> Type[T]`
            exprType = quoteType.argInfos.last  # `Expr[T]` or `Type[T]`
            exprType.argInfos.head  # T

    extension (tree: tpd.QuotePattern):
        open def bodyType(using Context): Type =
            """ Type of the quoted pattern"""
            quoteType = tree.tpe  # `Expr[T]` or `Type[T]`
            quoteType.argInfos.head  # T

    object AssertNotNull:
        """ Extractor for not-null assertions.
            A not-null assertion for reference `x` has the form `x.$asInstanceOf$[x.type & T]`.
        """
        def apply(tree: tpd.Tree, tpnn: Type)(using Context): tpd.Tree =
            tree.select(defn.Any_typeCast).appliedToType(AndType(tree.tpe, tpnn))

        def unapply(tree: tpd.TypeApply)(using Context): Option[tpd.Tree] =
            match tree:
            case TypeApply(Select(qual: RefTree, nme.asInstanceOfPM), arg :: Nil):
                match arg.tpe:
                case AndType(ref, nn1) if qual.tpe `eq` ref:
                    match qual.tpe.widen:
                    case OrNull(nn2) if nn1 `eq` nn2: Some(qual)
                    case _: `None`
                case _: `None`
            case _: `None`
    end AssertNotNull

    object ConstantValue:
        def unapply(tree: Tree)(using Context): Option[Any] =
            match tree:
            case Typed(expr, _): unapply(expr)
            case Inlined(_, Nil, expr): unapply(expr)
            case Block(Nil, expr): unapply(expr)
            case _:
                match tree.tpe.widenTermRefExpr.dealias.normalized:
                case ConstantType(Constant(x)): Some(x)
                case _: `None`

object TreeInfo:
    open class PurityLevel(open val x: Int) extends AnyVal:
        """ A purity level is represented as a bitset (expressed as an Int)"""
        open def >=(that: PurityLevel): Boolean = (x & that.x) == that.x
        """ `this` contains the bits of `that`"""

        open def min(that: PurityLevel): PurityLevel = new PurityLevel(x & that.x)
        """ The intersection of the bits of `this` and `that`"""

    val Path: PurityLevel = new PurityLevel(4)
    """ An expression is a stable path. Requires that expression is at least idempotent"""

    val Pure: PurityLevel = new PurityLevel(3)
    """ The expression has no side effects"""

    val Idempotent: PurityLevel = new PurityLevel(1)
    """ Running the expression a second time has no side effects. Implied by `Pure`."""

    val Impure: PurityLevel = new PurityLevel(0)

    val PurePath: PurityLevel = new PurityLevel(Pure.x | Path.x)
    """ A stable path that is evaluated without side effects"""

    val IdempotentPath: PurityLevel = new PurityLevel(Idempotent.x | Path.x)
    """ A stable path that is also idempotent"""
