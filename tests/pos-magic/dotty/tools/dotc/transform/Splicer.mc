# package dotty.tools.dotc
# package transform
from java.io import PrintWriter, StringWriter
from java.lang.reflect import InvocationTargetException, Method as JLRMethod
from dotty.tools.dotc.ast import tpd
from dotty.tools.dotc.core.Contexts import *
from dotty.tools.dotc.core.Decorators import *
from dotty.tools.dotc.core.Flags import *
from dotty.tools.dotc.core.NameKinds import FlatName
from dotty.tools.dotc.core.Names import Name
from dotty.tools.dotc.core.StdNames import *
from dotty.tools.dotc.core.Types import *
from dotty.tools.dotc.core.Symbols import *
from dotty.tools.dotc.core.Denotations import staticRef
from dotty.tools.dotc.core import TypeErasure
from dotty.tools.dotc.core.Constants import Constant
from dotty.tools.dotc.quoted import Interpreter
from dotty.tools.dotc.util import SrcPos
from scala.reflect import ClassTag
from dotty.tools.dotc.quoted import PickledQuotes, QuoteUtils
from scala.quoted import Quotes
from scala.quoted.runtime.impl import *
from dotty.tools.dotc.core import NameKinds

object Splicer:
    """ Utility class to splice quoted expressions"""
    from tpd import *
    from Interpreter import *

    def splice(tree: Tree, splicePos: SrcPos, spliceExpansionPos: SrcPos, classLoader: ClassLoader)(using Context): Tree =
        """ Splice the Tree for a Quoted expression. `${'{xyz}}` becomes `xyz`
            and for `$xyz` the tree of `xyz` is interpreted for which the
            resulting expression is returned as a `Tree`

            See: `Staging`
        """
        match tree:
        case Quote(quotedTree, Nil): quotedTree
        case _:
            val owner = ctx.owner
            val macroOwner = newSymbol(owner, nme.MACROkw, Macro | Synthetic, defn.AnyType, coord = tree.span)
            try:
                val sliceContext = SpliceScope.contextWithNewSpliceScope(splicePos.sourcePos).withOwner(macroOwner)
                inContext(sliceContext):
                    val oldContextClassLoader = Thread.currentThread().getContextClassLoader
                    Thread.currentThread().setContextClassLoader(classLoader)
                    try:
                        val interpreter = new SpliceInterpreter(splicePos, classLoader)
                        # Some parts of the macro are evaluated during the unpickling performed in quotedExprToTree
                        val interpretedExpr = interpreter.interpret[Quotes => scala.quoted.Expr[Any]](tree)

                        val interpretedTree =
                            interpretedExpr.fold(tree): macroClosure =>
                                PickledQuotes.quotedExprToTree(macroClosure(QuotesImpl()))

                        checkEscapedVariables(interpretedTree, macroOwner)
                    finally: Thread.currentThread().setContextClassLoader(oldContextClassLoader)
                .changeOwner(macroOwner, ctx.owner)
            except CompilationUnit.SuspendException as ex: raise ex
            except scala.quoted.runtime.StopMacroExpansion as ex:
                if not ctx.reporter.hasErrors:
                    report.error(
                        "Macro expansion was aborted by the macro without any errors reported. Macros should issue errors to end-users when aborting a macro expansion with StopMacroExpansion.",
                        splicePos
                    )
                # errors have been emitted
                ref(defn.Predef_undefined).withType(ErrorType(em"macro expansion was stopped"))
            except StopInterpretation as ex:
                report.error(ex.msg, ex.pos)
                ref(defn.Predef_undefined).withType(ErrorType(ex.msg))
            except Exception as ex:
                val msg =
                    em"Failed to evaluate macro.\n                |  Caused by {ex.getClass}: {if (ex.getMessage == None): "" else: ex.getMessage}\n                |    {ex.getStackTrace.takeWhile(_.getClassName != "dotty.tools.dotc.transform.Splicer$").drop(1).mkString("\n    ")}\n              "

                report.error(msg, spliceExpansionPos)
                ref(defn.Predef_undefined).withType(ErrorType(msg))

    def checkEscapedVariables(tree: Tree, expansionOwner: Symbol)(using Context): {tree} =
        """ Checks that no symbol that was generated within the macro expansion has an out of scope reference
            and that a class's primary constructor parameter is not referenced outside of that primary constructor
            within the macro expansion.
        """
        new TreeTraverser:
            private var locals := Set.empty[Symbol]
            private def markSymbol(sym: Symbol)(using Context): Unit = locals := locals + sym

            private def markDef(tree: Tree)(using Context): Unit =
                match tree:
                case (tree: DefTree): markSymbol(tree.symbol)
                case _: ()

            def traverse(tree: Tree)(using Context): Unit =
                def traverseOver(lastEntered: Set[Symbol]) =
                    try: traverseChildren(tree)
                    finally: locals := lastEntered

                match tree:
                case (tree: Ident) if isEscapedVariable(tree.symbol):
                    val sym = tree.symbol
                    report.error(
                        em"While expanding a macro, a reference to {sym} was used outside the scope where it was defined",
                        tree.srcPos
                    )
                case (tree: Ident) if isEscapedConstructorParam(tree.symbol):
                    val sym = tree.symbol

                    val msg =
                        em"While expanding a macro, a reference to primary constructor {sym} of {sym.owner.owner} was used outside of the primary constructor.\n              |\n              |Hint: Instead of using `Symbol.primaryConstructor.paramSymss` directly, get the analogous field members with `Symbol.fieldMembers`.\n              |"

                    report.error(msg, tree.srcPos)
                case DefDef(_, params, _, _) as tree:
                    markDef(tree)
                    val last = locals
                    params.flatten.foreach(markDef)
                    traverseOver(last)
                case Block(stats, _):
                    val last = locals
                    stats.foreach(markDef)
                    traverseOver(last)
                case CaseDef(pat, guard, body):
                    val last = locals
                    tpd.patVars(pat).foreach(markSymbol)
                    traverseOver(last)
                case _:
                    markDef(tree)
                    traverseChildren(tree)

            private def isEscapedVariable(sym: Symbol)(using Context): Boolean =  # symbol was generated within this macro expansion
                sym.exists and not sym.`is`(Package) and sym.owner.ownersIterator.exists(x => x == expansionOwner or #[ symbol was generated within another macro expansion ]# isMacroOwner(x) and not ctx.owner.ownersIterator.contains(x))
                and not locals.contains(sym)
            # symbol is not in current scope

            private def isEscapedConstructorParam(sym: Symbol)(using Context): Boolean =
                sym.exists and sym.`is`(Param) and sym.owner.isPrimaryConstructor and not locals.contains(sym)
                and not ctx.owner.ownersIterator.exists(_.isLocalDummy)
            # in top level of class's body
        .traverse(tree)
        tree

    def checkValidMacroBody(tree: Tree)(using Context): Unit =
        """ Check that the Tree can be spliced. `${'{xyz}}` becomes `xyz`
            and for `$xyz` the tree of `xyz` is interpreted for which the
            resulting expression is returned as a `Tree`

            See: `Staging`
        """
        match tree:
        case Quote(_, Nil): ()  # ok
        case _:
            type Env = Set[Symbol]

            def checkValidStat(tree: Tree)(using Env): Env =
                match tree:
                case (tree: ValDef) if tree.symbol.`is`(Synthetic):
                    # Check val from `foo(j = x, i = y)` which it is expanded to
                    # `val j$1 = x; val i$1 = y; foo(i = i$1, j = j$1)`
                    checkIfValidArgument(tree.rhs)
                    summon[Env] + tree.symbol
                case _:
                    report.error("Macro should not have statements", tree.srcPos)
                    summon[Env]

            def checkIfValidArgument(tree: Tree)(using Env): Unit =
                match tree:
                case Block(Nil, expr): checkIfValidArgument(expr)
                case Typed(expr, _): checkIfValidArgument(expr)
                case Apply(Select(Quote(body, _), nme.apply), _):
                    val noSpliceChecker =
                        new TreeTraverser:
                            def traverse(tree: Tree)(using Context): Unit =
                                match tree:
                                case Splice(_): report.error("Quoted argument of macros may not have splices", tree.srcPos)
                                case _: traverseChildren(tree)

                    noSpliceChecker.traverse(body)
                case Apply(TypeApply(fn, List(quoted)), _) if fn.symbol == defn.QuotedTypeModule_of: ()
                # OK

                case Literal(Constant(value)): ()
                # OK

                case NamedArg(_, arg): checkIfValidArgument(arg)
                case SeqLiteral(elems, _): elems.foreach(checkIfValidArgument)
                case (tree: Ident) if summon[Env].contains(tree.symbol) or tree.symbol.`is`(Inline, butNot = Method):
                    ()
                # OK

                case _:
                    val extra = if tree.span.isZeroExtent: ": " + tree.show else: ""
                    report.error(
                        s"Malformed macro parameter{extra}\n              |\n              |Parameters may only be:\n              | * Quoted parameters or fields\n              | * Literal values of primitive types\n              | * References to `inline val`s\n              |".stripMargin,
                        tree.srcPos
                    )

            def checkIfValidStaticCall(tree: Tree)(using Env): Unit =
                match tree:
                case closureDef(DefDef(_, ValDefs(ev :: Nil) :: Nil, _, _) as ddef) if ddef.symbol.info.isContextualMethod:
                    checkIfValidStaticCall(ddef.rhs)(using summon[Env] + ev.symbol)
                case Block(stats, expr):
                    val newEnv = stats.foldLeft(summon[Env])((env, stat) => checkValidStat(stat)(using env))
                    checkIfValidStaticCall(expr)(using newEnv)
                case Typed(expr, _): checkIfValidStaticCall(expr)
                case Apply(Select(Quote(quoted, Nil), nme.apply), _): ()
                # OK, canceled and warning emitted

                case Call(fn, args) if (fn.symbol.isConstructor and fn.symbol.owner.owner.`is`(Package)) or fn.symbol.`is`(Module) or fn.symbol.isStatic or (fn.qualifier.symbol.`is`(Module) and fn.qualifier.symbol.isStatic):
                    if (fn.symbol.flags.`is`(Inline)):
                        report.error("Macro cannot be implemented with an `inline` method", fn.srcPos)
                    args.flatten.foreach(checkIfValidArgument)
                case Call(fn, args) if fn.symbol.name.`is`(NameKinds.InlineAccessorName):
                    # TODO suggest use of @binaryAPI once we have the annotation
                    report.error(
                        i"Macro implementation is not statically accessible.\n              |\n              |Non-static inline accessor was generated in {fn.symbol.owner}\n              |".stripMargin,
                        tree.srcPos
                    )
                case _:
                    report.error(
                        "Malformed macro.\n              |\n              |Expected the splice ${...} to contain a single call to a static method.\n              |".stripMargin,
                        tree.srcPos
                    )

            checkIfValidStaticCall(tree)(using Set.empty)

    def isMacroOwner(sym: Symbol)(using Context): Boolean =
        sym.`is`(Macro, butNot = Method) and sym.name == nme.MACROkw
    """ Is this the dummy owner of a macro expansion"""

    def inMacroExpansion(using Context) = ctx.owner.ownersIterator.exists(isMacroOwner)
    """ Is this the dummy owner of a macro expansion"""

    private class SpliceInterpreter(pos: SrcPos, classLoader: ClassLoader)(using Context) extends Interpreter(pos, classLoader):
        """ Tree interpreter that evaluates the tree.
            Interpreter is assumed to start at quotation level -1.
        """
        override #[protected]# def interpretTree(tree: Tree)(#[implicit]# env: Env): Object =
            match tree:
            # Interpret level -1 quoted code `'{...}` (assumed without level 0 splices)
            case Apply(Select(Quote(body, _), nme.apply), _):
                val body1 =
                    match body:
                    case (expr: Ident) if expr.symbol.isAllOf(InlineByNameProxy):
                        # inline proxy for by-name parameter
                        expr.symbol.defTree.asInstanceOf[DefDef].rhs
                    case (tree: Inlined) if tree.inlinedFromOuterScope: tree.expansion
                    case _: body

                new ExprImpl(
                    Inlined(EmptyTree, Nil, QuoteUtils.changeOwnerOfTree(body1, ctx.owner)).withSpan(body1.span),
                    SpliceScope.getCurrent
                )
            # Interpret level -1 `Type.of[T]`
            case Apply(TypeApply(fn, quoted :: Nil), _) if fn.symbol == defn.QuotedTypeModule_of:
                new TypeImpl(QuoteUtils.changeOwnerOfTree(quoted, ctx.owner), SpliceScope.getCurrent)
            case _: super.interpretTree(tree)
