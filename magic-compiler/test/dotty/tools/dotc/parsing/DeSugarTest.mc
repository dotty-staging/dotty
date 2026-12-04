# package dotty.tools
# package dotc
# package parsing
from .Tokens import *
from .Parsers import *
from .core import *
from .ast.Trees import *
from .ast.Desugar import desugar
from .core import Mode
from .Contexts import Context

open class DeSugarTest extends ParserTest:
    from .dotty.tools.dotc.ast.untpd import *
    from .Mode import *
    val Expr = Mode(0)

    object DeSugar extends UntypedTreeMap:
        var curMode: Mode := Expr

        def withMode[T](mode: Mode)(op: => T) =
            saved = curMode
            curMode := mode
            try: op
            finally: curMode := saved

        def transform(tree: Tree, mode: Mode)(using Context): Tree = withMode(mode)(transform(tree))

        def transform(trees: List[Tree], mode: Mode)(using Context): List[Tree] =
            withMode(mode)(transform(trees))

        override def transform(tree: Tree)(using Context): Tree =
            tree1 = desugar(tree)(using ctx.withModeBits(curMode))
            match tree1:
            case TypedSplice(t): tree1
            case PostfixOp(od, op): PostfixOp(transform(od), op)
            case Select(qual, name): cpy.Select(tree1)(transform(qual, Expr), name)
            case Apply(fn, args): cpy.Apply(tree1)(transform(fn, Expr), transform(args))
            case TypeApply(fn, args): cpy.TypeApply(tree1)(transform(fn, Expr), transform(args, Type))
            case New(tpt): cpy.New(tree1)(transform(tpt, Type))
            case Typed(expr, tpt): cpy.Typed(tree1)(transform(expr), transform(tpt, Type))
            case CaseDef(pat, guard, body):
                cpy.CaseDef(tree1)(transform(pat, Pattern), transform(guard), transform(body))
            case SeqLiteral(elems, elemtpt): cpy.SeqLiteral(tree1)(transform(elems), transform(elemtpt))
            case UnApply(fun, implicits, patterns):
                cpy.UnApply(tree1)(transform(fun, Expr), transform(implicits), transform(patterns))
            case ValDef(name, tpt, _) as tree1:
                cpy.ValDef(tree1)(name, transform(tpt, Type), transform(tree1.rhs))
            case DefDef(name, paramss, tpt, _) as tree1:
                cpy.DefDef(tree1)(name, transformParamss(paramss), transform(tpt, Type), transform(tree1.rhs))
            case TypeDef(name, rhs) as tree1: cpy.TypeDef(tree1)(name, transform(rhs, Type))
            case Template(constr, _, _self_, _) as impl:
                cpy.Template(tree1)(
                    transformSub(constr),
                    transform(impl.parentsOrDerived),
                    Nil,
                    transformSub(_self_),
                    transform(impl.body, Expr)
                )
            case Thicket(trees): Thicket(flatten(trees `mapConserve` super.transform))
            case tree1: super.transform(tree1)

    def firstClass(stats: List[Tree]): String =
        match stats:
        case Nil: "<empty>"
        case TypeDef(name, _) :: _: name.toString
        case ModuleDef(name, _) :: _: name.toString
        case (pdef: PackageDef) :: _: firstClass(pdef)
        case stat :: stats: firstClass(stats)

    def firstClass(tree: Tree): String =
        match tree:
        case PackageDef(pid, stats): pid.show + "." + firstClass(stats)
        case _: "??? " + tree.getClass

    def desugarTree(tree: Tree): Tree =
        #println("***** desugaring " + firstClass(tree))
        DeSugar.transform(tree)

    def desugarAll() = parsedTrees `foreach` (desugarTree(_).show)
