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
