# package dotty.tools
# package dotc
# package transform
from .core import *
from .MegaPhase import *
from .Symbols import *
from .Contexts import *
from .Types import *
from .Decorators import *
from .NameOps import *
from .Names import *
from scala.collection.mutable import ListBuffer

open class InlinePatterns extends MiniPhase:
    """ Rewrite an application

          ```
          {new { def unapply[T1, ..., Tm](x0: X0)(x1: X1,..., xn: Xn) = b }}.unapply[S1, ..., Sm](y0)(y1, ..., yn)
          ```

        where

          - the method is `unapply` or `unapplySeq`

        to

          [Ti := Si, xi := yi]b

        This removes placeholders added by inline `unapply`/`unapplySeq` patterns
        and the `unapply`/`unapplySeq` methods synthesized for Java record patterns.
    """
    from .ast.tpd import *
    override open def phaseName: String = InlinePatterns.name
    override open def description: String = InlinePatterns.description
    # This phase needs to run after because it need to transform trees that are generated
    # by the pattern matcher but are still not visible in that group of phases.
    override open def runsAfterGroupsOf: Set[String] = Set(PatternMatcher.name)

    override open def transformApply(app: Apply)(using Context): Tree =
        if app.symbol.name.isUnapplyName and not app.tpe.isInstanceOf[MethodicType]:
            match app:
            case App(Select(fn, name), argss):
                app1 = betaReduce(app, fn, name, argss)
                if app1 `ne` app: report.log(i"beta reduce {app} -> {app1}")
                app1
            case _: app
        else: app

    private object App:
        def unapply(app: Tree): (Tree, List[List[Tree]]) =
            match app:
            case Apply(App(fn, argss), args): (fn, argss :+ args)
            case TypeApply(App(fn, argss), targs): (fn, argss :+ targs)
            case _: (app, Nil)

    # TODO merge with BetaReduce.scala
    private def betaReduce(tree: Apply, fn: Tree, name: Name, argss: List[List[Tree]])(using Context): Tree =
        match fn:
        case Block(TypeDef(_, template: Template) :: Nil, Apply(Select(New(_), _), Nil)) if template.constr.rhs.isEmpty:
            match template.body:
            case List(DefDef(`name`, _, _, _) as ddef):
                bindings = new ListBuffer[DefTree]
                match BetaReduce.reduceApplication(ddef, argss, bindings):
                case Some(expansion1):
                    bindings1 = bindings.result()
                    seq(bindings1, expansion1)
                case `None`: tree
            case _: tree
        case _: tree

object InlinePatterns:
    val name: String = "inlinePatterns"
    val description: String = "remove placeholders of inlined patterns"
