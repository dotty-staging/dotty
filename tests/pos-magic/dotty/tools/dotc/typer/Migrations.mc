# package dotty.tools
# package dotc
# package typer
from core import *
from ast import *
from Contexts import *
from Types import *
from Flags import *
from Names import *
from StdNames import *
from Symbols import *
from Trees import *
from ProtoTypes import *
from Decorators import *
import config.MigrationVersion as mv
from config.Feature import sourceVersion, migrateTo3
from config.SourceVersion import *
from reporting import *
from NameKinds import ContextBoundParamName
from rewrites.Rewrites import patch
from util.Spans import Span
from rewrites import Rewrites
from dotty.tools.dotc.rewrites.Rewrites import ActionPatch
from dotty.tools.dotc.util import SourcePosition

trait Migrations:
    """ A utility trait containing source-dependent deprecation messages
        and migrations.
    """
    val self: Typer
    from tpd import *

    inline def migrate[T](inline migration: T): T =
        """ Run `migration`, asserting we are in the proper Typer (not a ReTyper)"""
        assert(not self.isInstanceOf[ReTyper])
        migration

    inline def migrate(inline migration: Unit): Unit = if not self.isInstanceOf[ReTyper]: migration
    """ Run `migration`, provided we are in the proper Typer (not a ReTyper)"""

    def kindProjectorQMark(tree: untpd.TypeDef, sym: Symbol)(using Context): Unit =
        """ Flag & migrate `?` used as a higher-kinded type parameter
            Warning in 3.0-migration, error from 3.0
        """
        if tree.name `eq` tpnme.? :
            val addendum =
                if sym.owner.`is`(TypeParam): ", use `_` to denote a higher-kinded type parameter" else: ""

            val namePos = tree.sourcePos.withSpan(tree.nameSpan)
            report.errorOrMigrationWarning(em"`?` is not a valid type name{addendum}", namePos, mv.Scala2to3)

    def typedAsFunction(tree: untpd.PostfixOp, pt: Type)(using Context): Tree =
        val untpd.PostfixOp(qual, Ident(nme.WILDCARD)) = (tree: @unchecked)
        val pt1 = if (defn.isFunctionNType(pt)): pt else: AnyFunctionProto
        val nestedCtx = ctx.fresh.setNewTyperState()
        val res = typed(qual, pt1)(using nestedCtx)
        match res:
        case blockEndingInClosure(_, _, _): ()
        case _:
            val recovered = typed(qual)(using ctx.fresh.setExploreTyperState())
            if not defn.isFunctionType(recovered.tpe.widen):
                lazy val msg = OnlyFunctionsCanBeFollowedByUnderscore(recovered.tpe.widen, tree)
                report.errorOrMigrationWarning(msg, tree.srcPos, mv.Scala2to3)
                if mv.Scala2to3.needsPatch:
                    # Under -rewrite, patch `x _` to `(() => x)`
                    msg.actions.headOption.foreach(Rewrites.applyAction)
                    return typed(untpd.Function(Nil, qual), pt)
        nestedCtx.typerState.commit()
        def functionPrefixSuffix(arity: Int) = if (arity > 0): ("", "") else: ("(() => ", "())")
        lazy val (prefix, suffix) =
            match res:
            case Block(DefDef(_, vparams :: Nil, _, _) :: Nil, _: Closure): functionPrefixSuffix(vparams.length)
            case Block(ValDef(_, _, _) :: Nil, Block(DefDef(_, vparams :: Nil, _, _) :: Nil, _: Closure)):
                functionPrefixSuffix(vparams.length)
            case _ if defn.isFunctionType(res.tpe.widen): ("", "")
            case _: ("(() => ", ")")
        val mversion = mv.FunctionUnderscore

        def remedy =
            if ((prefix + suffix).isEmpty): "simply leave out the trailing ` _`"
            else: s"use `{prefix}<function>{suffix}` instead"

        def rewrite = Message.rewriteNotice("This construct", mversion.patchFrom)
        report.errorOrMigrationWarning(
            em"The trailing ` _` for eta-expansion is unnecessary;\n        |the compiler performs eta-expansion automatically, so you can write the function value directly instead.{rewrite}",
            tree.srcPos,
            mversion
        )
        if mversion.needsPatch:
            patch(Span(tree.span.start), prefix)
            patch(Span(qual.span.end, tree.span.end), suffix)
        res

    def contextBoundParams(tree: Tree, tp: Type, pt: FunProto)(using Context): Unit =
        """ Flag & migrate explicit normal arguments to parameters coming from context bounds
            Warning in 3.4, error in 3.5, rewrite in 3.5-migration.
        """
        val mversion = mv.ExplicitContextBoundArgument

        def isContextBoundParams =
            match tp.stripPoly:
            case MethodType(ContextBoundParamName(_) :: _): True
            case _: False

        if sourceVersion.isAtLeast(`3.4`) and isContextBoundParams and pt.applyKind != ApplyKind.Using:
            def rewriteMsg = if pt.args.isEmpty: "" else: Message.rewriteNotice("This code", mversion.patchFrom)
            report.errorOrMigrationWarning(
                em"Context bounds will map to context parameters.\n            |A `using` clause is needed to pass explicit arguments to them.{rewriteMsg}",
                tree.srcPos,
                mversion
            )
            match tree:
            case Apply(TypeApply(Select(New(_), _), _) as ta, Nil):
                # Remove empty arguments for calls to new that may precede the context bound.
                # They are no longer necessary.
                patch(Span(ta.span.end, pt.args.head.span.start - 1), "")
            case _: ()
            if mversion.needsPatch and pt.args.nonEmpty: patch(Span(pt.args.head.span.start), "using ")
    end contextBoundParams

    def implicitParams(tree: Tree, tp: MethodOrPoly, pt: FunProto)(using Context): Unit =
        """ Report implicit parameter lists and rewrite implicit parameter list to contextual params"""
        val mversion = mv.ImplicitParamsWithoutUsing
        if tp.companion == ImplicitMethodType and pt.applyKind != ApplyKind.Using and pt.args.nonEmpty and pt.args.head.span.exists:
            # The application can only be rewritten if it uses parentheses syntax.
            # See issue #22927 and related tests.
            val hasParentheses = checkParentheses(tree, pt)
            val rewriteMsg = if hasParentheses: Message.rewriteNotice("This code", mversion.patchFrom) else: ""

            def withActions =
                val message =
                    em"Implicit parameters should be provided with a `using` clause.{rewriteMsg}\n              |To disable the warning, please use the following option:\n              |  \"-Wconf:msg=Implicit parameters should be provided with a `using` clause:s\"\n              |"

                val codeAction =
                    CodeAction(
                        title = "Add `using` clause",
                        description = `None`,
                        patches = List(ActionPatch(pt.args.head.startPos.sourcePos, "using "))
                    )

                message.withActions(codeAction)

            report.errorOrMigrationWarning(withActions, pt.args.head.srcPos, mversion)
            if hasParentheses and mversion.needsPatch: patchImplicitParams(tree, pt)
    end implicitParams

    private def checkParentheses(tree: Tree, pt: FunProto)(using Context): Boolean =
        val ptSpan = pt.args.head.span
        ptSpan.exists and tree.span.exists and:
            val content = ctx.source.textContent()
            val idx = content.indexOf("(", #[fromIndex =]# tree.span.end)
            0 <= idx and idx < ptSpan.start

    private def patchImplicitParams(tree: Tree, pt: FunProto)(using Context): Unit =
        patch(Span(pt.args.head.span.start), "using ")

    object ImplicitToGiven:
        def valDef(vdef: ValDef)(using Context): Unit =
            if ctx.settings.YimplicitToGiven.value and vdef.symbol.`is`(Implicit) and not vdef.symbol.isParamOrAccessor:
                val implicitSpan =
                    vdef.mods.mods.collectFirst:
                        case (mod: untpd.Mod.Implicit): mod.span
                    .get

                patch(Span(implicitSpan.start, implicitSpan.end + 1), "")
                patch(Span(vdef.mods.mods.last.span.end + 1, vdef.namePos.span.start), "given ")

        def defDef(ddef: DefDef)(using Context): Unit =
            if ctx.settings.YimplicitToGiven.value and ddef.symbol.`is`(Implicit) and not ddef.symbol.isParamOrAccessor and not ddef.symbol.isOldStyleImplicitConversion():
                val implicitSpan =
                    ddef.mods.mods.collectFirst:
                        case (mod: untpd.Mod.Implicit): mod.span
                    .get

                patch(Span(implicitSpan.start, implicitSpan.end + 1), "")
                patch(Span(ddef.mods.mods.last.span.end + 1, ddef.namePos.span.start), "given ")
                # remove empty parentheses
                patch(Span(ddef.namePos.span.end, ddef.tpt.span.start), ": ")
                match ddef.tpt:
                case (refinedType: untpd.RefinedTypeTree):
                    patch(refinedType.span.startPos, "(")
                    patch(refinedType.span.endPos, ")")
                case _: ()

        def implicitParams(tree: Tree, tp: MethodOrPoly, pt: FunProto)(using Context): Unit =  # let's not needlessly repeat the patch
            if ctx.settings.YimplicitToGiven.value and not mv.ExplicitContextBoundArgument.needsPatch and tp.companion == ImplicitMethodType and pt.applyKind != ApplyKind.Using and pt.args.nonEmpty and checkParentheses(tree, pt):
                patchImplicitParams(tree, pt)

    object AppToMain:
        """ Under `-Yapp-to-main`, rewrite `object Foo extends App { body }` into an object
            with an explicit `main` method, dropping the deprecated `scala.App` parent
            (see issue #559).

            The rewrite preserves a leading run of member definitions as object members and
            wraps the trailing executable statements into `main`, keeping the brace vs.
            braceless style of the source. This is safe because such members keep their
            visibility and their initialization order is unchanged (object initialization
            still runs them, in source order, before `main`).

            Anything that cannot be rewritten safely is left untouched and reported with a
            diagnostic pointing at `@main`, so the user knows why it was skipped. This
            covers definitions that only inherit `App`/`DelayedInit` indirectly, a `class`,
            `App` mixed with other parents, a self type, a body that uses `App`-specific
            API such as `executionStart`, member definitions interleaved with statements,
            an unsupported single-line body, and overlap with another active rewrite.
        """
        private val mainHeader = "def main(args: Array[String]): Unit ="

        def rewrite(cdef: untpd.TypeDef, impl: untpd.Template, typedImpl: tpd.Template, cls: ClassSymbol)(using Context): Unit =
            """ @param impl       the untyped template, used for the parent list and self type
                @param typedImpl  the typed template, used for the body split and semantic checks
            """
            if not ctx.settings.YappToMain.value: return
            # Candidates are everything inheriting the deprecated `App`/`DelayedInit`,
            # so that even indirect inheritance is surfaced; only a direct `App` parent
            # is actually rewritten.
            val derivesApp = cls.derivesFrom(defn.AppClass)
            val derivesDelayedInit = cls.derivesFrom(defn.DelayedInitClass)
            if not derivesApp:
                # `DelayedInit` without `App` is not an application entry point, so there is
                # no `@main`-style rewrite to offer; the pattern must be refactored by hand.
                if derivesDelayedInit:
                    report.warning(
                        em"{cls} inherits from the deprecated `DelayedInit`, for which there is no automatic rewrite.\n                |`DelayedInit` is not an application entry point; refactor the deferred-initialization pattern by hand (for example into an explicit method or the constructor body).",
                        cdef.srcPos
                    )
                return

            def cannot(reason: String): Unit =
                report.warning(
                    em"{cls} inherits from the deprecated `App` but could not be rewritten to an explicit `main` method: {reason}.\n              |Migrate it by hand, preferably to a `@main` method: https://docs.scala-lang.org/scala3/book/methods-main-methods.html",
                    cdef.srcPos
                )

            val appParent = typedImpl.parents.find(_.tpe.classSymbol == defn.AppClass)
            # Objects carry a synthetic `_: Foo.type` self; a user-written `self =>`
            # would have a real name and sits inside the body, so it is out of scope.
            # The untyped `impl` is only needed for the parent count: `typedImpl.parents`
            # includes the synthesized superclass (`Object`, as `App` is a trait), so it
            # cannot tell a sole `App` parent from `App with X`.
            if appParent.isEmpty: cannot("only an `object` that directly extends `App` can be rewritten")
            else if not cls.`is`(ModuleClass): cannot("only an `object` can be rewritten")
            else if typedImpl._self_.name != nme.WILDCARD: cannot("it declares a self type")
            else if impl.parents.lengthIs != 1: cannot("`App` is mixed with other parents")
            else:
                # Keep only the user-written statements: an empty `{}` desugars to a spanless
                # synthetic `()`, and an inline def appends a synthetic accessor to the body;
                # filtering both leaves exactly the source layout the user wrote.
                val stmts = typedImpl.body.filter(t => t.span.exists and not t.symbol.`is`(Synthetic))

                # A safe split keeps a leading run of template members as object members and
                # moves the trailing statements into `main`. Besides definitions, `import`
                # and `export` are template-level constructs (exports add client-visible
                # members) and must stay in the object, never move into `main`.
                def isTemplateMember(t: tpd.Tree) =
                    t.isInstanceOf[tpd.MemberDef] or t.isInstanceOf[tpd.ImportOrExport]

                val (leadingDefs, rest) = stmts.span(isTemplateMember)
                # A preserved member is unsafe if it references `App`-only API (where even
                # `args` is unavailable outside `main`) or overrides an `App`/`DelayedInit`
                # member (the `override` would dangle once the parent is dropped). Statements
                # moved into `main` may use the `args` parameter freely.
                if rest.exists(isTemplateMember):
                    cannot:
                        "its definitions, imports or exports are interleaved with statements, which would change their meaning"
                else if leadingDefs.exists(d => usesAppMember(d, allowArgs = False) or overridesAppApi(d)):
                    cannot:
                        "a member it keeps uses or overrides `App`-specific API such as `args`, `delayedInit` or `executionStart`"
                else if rest.exists(usesAppMember(_, allowArgs = True)):
                    cannot("its body uses `App`-specific API such as `executionStart`")
                else if stmts.nonEmpty and rest.isEmpty: cannot("its body has no statements to run in `main`")
                else:
                    # `rest` is the statements to wrap (empty only when the whole body is empty).
                    wrapIntoMain(cdef, appParent.get, rest).foreach(cannot)

        private def usesAppMember(tree: tpd.Tree, allowArgs: Boolean)(using Context): Boolean =
            """ Does `tree` reference an inherited `App` member that would no longer be
                available after the rewrite? When `allowArgs` is set, an unqualified `args`
                reference is exempt because statements moved into `main` see it as a parameter.
                Preserved members stay outside `main`, so for them `allowArgs` must be false.
            """
            def isAppMember(sym: Symbol) = sym.exists and sym.maybeOwner == defn.AppClass
            tree.existsSubTree:
                case (id: tpd.Ident): isAppMember(id.symbol) and not (allowArgs and id.symbol.name == nme.args)
                case (sel: tpd.Select): isAppMember(sel.symbol)
                case _: False

        private def overridesAppApi(tree: tpd.Tree)(using Context): Boolean =
            """ Does `tree`'s symbol override or implement a member of `App`/`DelayedInit`?
                Keeping such a member would leave an `override` of a parent the rewrite drops.
            """
            val sym = tree.symbol
            sym.exists
            and sym.allOverriddenSymbols.exists(ov => ov.owner == defn.AppClass or ov.owner == defn.DelayedInitClass)

        private def wrapIntoMain(cdef: untpd.TypeDef, appParent: tpd.Tree, stmts: List[tpd.Tree])(using Context): Option[String] =
            """ Emit the patches that wrap `stmts` into a `main` method, dropping `extends App`.
                Returns `None` on success or `Some(reason)` if the source layout is not
                supported, so the caller can report it instead of silently doing nothing.
            """
            val src = ctx.source
            val content = src.textContent()
            val appStart = appParent.span.start
            val appEnd = appParent.span.end
            def isHSpace(c: Char) = c == " " or c == "\t"

            # Leading whitespace of the source line containing `offset`.
            def lineIndent(offset: Int): String =
                val ls = src.startOfLine(offset)
                var k := ls
                while k < content.length and isHSpace(content(k)): k += 1
                content.substring(ls, k)

            # Is `offset` preceded on its line only by whitespace?
            def startsOwnLine(offset: Int): Boolean =
                (src.startOfLine(offset) `until` offset).forall(i => isHSpace(content(i)))

            # Start offset of ` extends App`, consuming the whitespace before `extends`.
            def extendsStart: Int =
                val kw = "extends"

                def matchesAt(i: Int) =
                    i + kw.length <= content.length and kw.indices.forall(j => content(i + j) == kw(j))

                var i := appStart - kw.length
                while i >= 0 and not matchesAt(i): i -= 1
                if i < 0: -1
                else:
                    var s := i
                    while s > 0 and content(s - 1).isWhitespace: s -= 1
                    s

            # A directly `App`-extending object always has an `extends` keyword in source.
            val delStart = extendsStart
            assert(delStart >= 0, i"missing `extends` clause for {appParent}")
            # First non-horizontal-space character after `App` decides the body style.
            var afterApp := appEnd
            while afterApp < content.length and isHSpace(content(afterApp)): afterApp += 1
            val next = if afterApp < content.length: content(afterApp) else: " "
            val objIndent = lineIndent(cdef.span.start)
            # Bail out if another active rewrite (e.g. `-indent`/`-no-indent`) already
            # patches our region; emitting overlapping patches would crash writeBack.
            def conflicts(end: Int): Boolean = Rewrites.overlapsPatch(src, Span(delStart, end))

            val conflictReason =
                "it overlaps another active rewrite (for example `-indent`); run `-Yapp-to-main` without other rewrite options"

            if stmts.isEmpty:
                # The whole body is empty: replace ` extends App` (and any `{}`) with an
                # empty braceless `main`.
                val endRegion =
                    if next == "{":
                        var k := afterApp + 1
                        while k < content.length and content(k) != "}": k += 1
                        if k < content.length: k + 1 else: appEnd
                    else: appEnd

                if conflicts(endRegion): return Some(conflictReason)
                patch(Span(delStart, endRegion), s":\n{objIndent}  {mainHeader} ()")
                return `None`
            val firstStmt = stmts.head.span.start
            val lastStmt = stmts.last.span.end
            # We insert the `main` header at the first statement's line start and re-indent
            # by line, so a single-line body (`extends App { stmt }` / `extends App: stmt`,
            # where the statement shares its line with the brace/colon) is not supported.
            if not startsOwnLine(firstStmt): return Some("its statements are not laid out on their own lines")
            val firstStmtLine = src.offsetToLine(firstStmt)
            val lastStmtLine = src.offsetToLine(lastStmt - 1)
            val bodyIndent = lineIndent(firstStmt)

            # Re-indent the statement lines after the first by two spaces (the first line's
            # extra indent is folded into the inserted `main` header to avoid two patches
            # sharing an offset).
            def reindentStmtTail(): Unit =
                var line := firstStmtLine + 1
                while line <= lastStmtLine:
                    val ls = src.lineToOffset(line)
                    var k := ls
                    while k < content.length and isHSpace(content(k)): k += 1
                    if k < content.length and content(k) != "\n": patch(Span(ls), "  ")
                    line += 1

            match next:
            case ":":
                if conflicts(lastStmt): return Some(conflictReason)
                patch(Span(delStart, appEnd), "")
                patch(Span(src.startOfLine(firstStmt)), s"{bodyIndent}{mainHeader}\n  ")
                reindentStmtTail()
                `None`
            case "{":
                # Locate the object's closing brace and require it on its own line.
                var close := lastStmt
                while close < content.length and content(close) != "}": close += 1
                if close >= content.length or src.offsetToLine(close) <= lastStmtLine:
                    Some("its closing brace is not on its own line")
                else if conflicts(close + 1): Some(conflictReason)
                else:
                    patch(Span(delStart, appEnd), "")
                    patch(Span(src.startOfLine(firstStmt)), s"{bodyIndent}{mainHeader} {{\n  ")
                    reindentStmtTail()
                    patch(Span(src.startOfLine(close)), s"{bodyIndent}}}\n")
                    `None`
            case _: Some("its body layout is not supported")
        end wrapIntoMain
end Migrations
