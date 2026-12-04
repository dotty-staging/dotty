# package dotty.tools
from .dotc.ast import tpd
from .dotc.ast.tpd import *
from .dotc.core.Contexts import Context, atPhase
from .dotty.tools.dotc.core.Phases import typerPhase, erasurePhase
from .dotc.core.Symbols import Symbol
from .dotc.core.Decorators import *
from .dotc.core.Types import Type
from scala.util.CommandLineParser import FromString

object DottyTypeStealer extends DottyTest:
    @main def printTypes(source: String, kind: DottyTypeStealer.Kind, typeStrings: *String) =
        """Pass a string representing a Scala source file,
           and then some type signatures referencing prior definitions.

           The type signatures will then be printed as raw data structures.

           @param source top level Scala definitions, e.g. `"class O { type X }"`
           @param kind the kind of type we are inspecting [`rhs`, `method`, `class`, `type`]
           @param typeStrings Scala type signatures, e.g. `"O#X"`

           @syntax markdown
        """
        val (_, tpes) = DottyTypeStealer.stealType(source, kind, *typeStrings)
        tpes.foreach(t => println(s"{t} [{t.getClass}]"))

    @main def printTypesAndErasure(source: String, kind: DottyTypeStealer.Kind, typeStrings: *String): Unit =
        """Pass a string representing a Scala source file,
           and then some type signatures referencing prior definitions.

           The type signatures will then be printed comparing between phase
           `typer` where types are as Scala understands them and phase `erasure`,
           which models the JVM types.

           @param source top level Scala definitions, e.g. `"class O { type X }"`
           @param kind the kind of type we are inspecting [`rhs`, `method`, `class`, `type`]
           @param typeStrings Scala type signatures, e.g. `"O#X"`

           @syntax markdown
        """
        val (ictx, vdefs) = DottyTypeStealer.stealMember("erasure", source, kind, *typeStrings)
        witness val given_Context: Context = ictx
        for vdef in vdefs:
            println(i"info @ typer   => {atPhase(typerPhase.next)(vdef.info)}")
            println(i"info @ erasure => {atPhase(erasurePhase.next)(vdef.info)}")
    end printTypesAndErasure

    witness val given_FromString_Kind: FromString[Kind] =
        kind =>
            if kind == "":
                println(s"assuming kind `{Kind.rhs}`")
                Kind.rhs
            else: Kind.valueOf(kind)

    enum Kind:
        case `rhs`, `method`, `class`, `type`

        def format(name: String, arg: String) =
            match self:
            case `rhs`: s"val {name}: {arg} = ???"
            case `method`: s"def {name} {arg} = ???"
            case `class`: s"class {name} {arg}"
            case `type`: s"type {name} {arg}"

    def stealType(source: String, kind: Kind, typeStrings: *String): (Context, List[Type]) =
        val (scontext, members) = stealMember("typer", source, kind, *typeStrings)
        witness val given_Context: Context = scontext
        (scontext, members.map(_.info))

    def stealMember(lastPhase: String, source: String, kind: Kind, typeStrings: *String): (Context, List[Symbol]) =
        dummyName = "x_x_x"

        vals =
            typeStrings.zipWithIndex.map:
                case (s, x): kind.format(dummyName + x, s)
            .mkString("\n")

        gatheredSource = s" {source}\n object A{dummyName} {{{vals}}}"
        var scontext: Context | Null := None
        var members: List[Symbol] | Null := None
        checkCompile(lastPhase, gatheredSource): (tree, context) =>
            witness val given_Context: Context = context

            val findMemberDef: (List[MemberDef], tpd.Tree) => List[MemberDef] =
                (acc, tree) =>
                    match tree:
                    case (t: DefDef) if t.name.startsWith(dummyName): t :: acc
                    case (t: ValDef) if t.name.startsWith(dummyName): t :: acc
                    case (t: TypeDef) if t.name.startsWith(dummyName): t :: acc
                    case _: acc

            d = new DeepFolder[List[MemberDef]](findMemberDef).foldOver(Nil, tree)
            members := d.map(_.symbol).reverse
            scontext := context
        (scontext.nn, members.nn)
