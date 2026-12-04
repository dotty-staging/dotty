# package dotty.tools
# package dotc
# package parsing
from .org.junit import Test
from .org.junit.Assert import *
from .ast.Trees import mods
from .ast.untpd import *
from .ast import Trees as d
from .Parsers import Parser
from .util import SourceFile
from .core.Contexts import *
from .core import Flags

object ModifiersParsingTest:
    witness val given_Context: Context = (new ContextBase).initialCtx

    def parse(code: String): Tree =
        val (_, stats) = new Parser(SourceFile.virtual("<meta>", code)).templateStatSeq()
        match stats:
        case List(stat): stat
        case stats: Thicket(stats)

    extension (code: Tree):
        def firstConstrValDef: ValDef =
            match code:
            case d.TypeDef(_, d.Template(constr, _, _, _)): constr.termParamss.head.head

        def firstTypeParam: TypeDef =
            match code:
            case d.TypeDef(_, d.Template(constr, _, _, _)): constr.leadingTypeParams.head

        def defParam(i: Int): ValDef =
            match code:
            case d.DefDef(_, _, _, _) as code: code.termParamss.head.toArray.apply(i)

        def defParam(i: Int, j: Int): ValDef =
            match code:
            case d.DefDef(_, _, _, _) as code: code.termParamss.toArray.apply(i).toArray.apply(j)

        def funParam(i: Int): Tree =
            match code:
            case Function(params, _): params.toArray.apply(i)

        def field(i: Int): Tree =
            match code:
            case d.TypeDef(_, t: Template): t.body.toArray.apply(i)

        def field(name: String): Tree =
            match code:
            case d.TypeDef(_, t: Template):
                t.body.find:
                    case (m: MemberDef): m.name.show == name
                    case _: False
                .get

        def stat(i: Int): Tree =
            match code:
            case d.Block(stats, expr): if (i < stats.length): stats.toArray.apply(i) else: expr

        def modifiers: List[Mod] =
            match code:
            case (t: MemberDef): t.mods.mods

class ModifiersParsingTest:
    from .ModifiersParsingTest import *, witness *

    @Test def valDef =
        var source := parse("class A(var a: Int)")
        assert(source.firstConstrValDef.modifiers == List(Mod.Var()))
        source := parse("class A(val a: Int)")
        assert(source.firstConstrValDef.modifiers == List())
        source := parse("class A(private val a: Int)")
        assert(source.firstConstrValDef.modifiers == List(Mod.Private()))
        source := parse("class A(protected var a: Int)")
        assert(source.firstConstrValDef.modifiers == List(Mod.Protected(), Mod.Var()))
        source := parse("class A(protected implicit val a: Int)")
        assert(source.firstConstrValDef.modifiers == List(Mod.Protected(), Mod.Implicit()))
        source := parse("class A[T]")
        assert(source.firstTypeParam.modifiers == List())

    @Test def typeDef =
        var source := parse("class A")
        assert(source.modifiers == List())
        source := parse("sealed class A")
        assert(source.modifiers == List(Mod.Sealed()))
        source := parse("implicit class A")
        assert(source.modifiers == List(Mod.Implicit()))
        source := parse("abstract sealed class A")
        assert(source.modifiers == List(Mod.Abstract(), Mod.Sealed()))

    @Test def fieldDef =
        source =
            parse:
                "\n        | class A {\n        |   lazy var a = ???\n        |   lazy private val b = ???\n        |   final val c = ???\n        |\n        |   abstract override def f: Boolean\n        |   inline def g(n: Int) = ???\n        | }\n      ".stripMargin

        assert(source.field("a").modifiers == List(Mod.Lazy(), Mod.Var()))
        assert(source.field("b").modifiers == List(Mod.Lazy(), Mod.Private()))
        assert(source.field("c").modifiers == List(Mod.Final()))
        assert(source.field("f").modifiers == List(Mod.Abstract(), Mod.Override()))
        assert(source.field("g").modifiers == List(Mod.Inline()))

    @Test def paramDef =
        var source: Tree := parse("def f(inline a: Int) = ???")
        assert(source.defParam(0).modifiers == List(Mod.Inline()))
        source := parse("def f(implicit a: Int, b: Int) = ???")
        assert(source.defParam(0).modifiers == List(Mod.Implicit()))
        assert(source.defParam(1).modifiers == List())
        source := parse("def f(x: Int, y: Int)(implicit a: Int, b: Int) = ???")
        assert(source.defParam(0, 0).modifiers == List())
        assert(source.defParam(1, 0).modifiers == List(Mod.Implicit()))

    @Test def blockDef =
        var source: Tree := parse("implicit val x : A = ???")
        assert(source.modifiers == List(Mod.Implicit()))
        source := parse("implicit var x : A = ???")
        assert(source.modifiers == List(Mod.Implicit(), Mod.Var()))
        source := parse("{ implicit var x : A = ??? }")
        assert(source.stat(0).modifiers == List(Mod.Implicit(), Mod.Var()))
        source := parse("{ implicit x => x * x }")
        assert(source.stat(0).funParam(0).modifiers == List(Mod.Implicit()))
