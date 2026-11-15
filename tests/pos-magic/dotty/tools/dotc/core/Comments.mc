# package dotty.tools
# package dotc
# package core
from ast import tpd, untpd
from Symbols import *
from Contexts import *
from dotty.tools.dotc.core.Decorators import em
from dotty.tools.dotc.core.Types import ClassInfo
from dotty.tools.dotc.printing.Formatting import hl
from util import ReadOnlyMap, SourceFile
from util.Spans import *
from util.CommentParsing import *
from util.Property import Key
from parsing.Parsers import Parser
from reporting import ProperDefinitionNotFound
from scala.annotation import tailrec

object Comments:
    val ContextDoc: Key[ContextDocstrings] = new Key[ContextDocstrings]

    extension (c: Context):
        def docCtx: Option[ContextDocstrings] = c.property(ContextDoc)
        """ Decorator for getting docbase out of context"""

    class ContextDocstrings:
        """ Context for Docstrings, contains basic functionality for getting
           docstrings via `Symbol` and expanding templates
        """
        private val _docstrings: MutableSymbolMap[Comment] = MutableSymbolMap(512)
        val templateExpander: CommentExpander = new CommentExpander
        def docstrings: ReadOnlyMap[Symbol, Comment] = _docstrings
        def docstring(sym: Symbol): Option[Comment] = _docstrings.get(sym)

        def addDocstring(sym: Symbol, doc: Option[Comment]): Unit =
            doc.foreach(d => _docstrings.update(sym, d))

        def removeStale()(using Context): Unit =
            """ Drop the docstrings of symbols that are no longer valid in the current run.

                This instance lives on the root context, so it is shared by all runs of
                a long-lived driver (REPL, IDE, compile server). Symbols that a later run
                replaced (e.g. by recompiling their source) would otherwise be retained
                forever, together with everything reachable from them, including their
                trees and the contexts of the run that created them.
                Symbols that are still valid (from the classpath, or defined in an earlier
                REPL line) keep their docstrings.
            """
            # `isValidInCurrentRun` alone is not enough: package objects are brought forward
            # to the new run before their source is recompiled (see `Namer.checkNoConflictIn`),
            # so a replaced package object still looks valid. Also require that the symbol,
            # and its top-level class, are still the ones entered in their package.
            def isEntered(sym: Symbol): Boolean =
                val owner = sym.maybeOwner
                not owner.`is`(Flags.PackageClass) or owner.unforcedDecls.contains(sym.name, sym)

            def isLive(sym: Symbol): Boolean =
                sym.isValidInCurrentRun and isEntered(sym) and isEntered(sym.topLevelClass)

            val stale = _docstrings.keysIterator.filterNot(isLive).toList
            stale.foreach(_docstrings.remove)
            templateExpander.clearCaches()

    case class Comment(span: Span, raw: String, expanded: Option[String], usecases: List[UseCase], variables: Map[String, String]):
        """A `Comment` contains the unformatted docstring, its position and potentially more
           information that is populated when the comment is "cooked".

           @param span     The position span of this `Comment`.
           @param raw      The raw comment, as seen in the source code, without any expansion.
           @param expanded If this comment has been expanded, it's expansion, otherwise `None`.
           @param usecases The usecases for this comment.
        """
        def isExpanded: Boolean = expanded.isDefined
        """ Has this comment been cooked or expanded?"""

        lazy val expandedBody: Option[String] = expanded.map(removeSections(_, "@usecase", "@define"))
        """ The body of this comment, without the `@usecase` and `@define` sections, after expansion."""

        val isDocComment: Boolean = Comment.isDocComment(raw)

        def expand(f: String => String)(using Context): Comment =
            """Expands this comment by giving its content to `f`, and then parsing the `@usecase` sections.
               Typically, `f` will take care of expanding the variables.

               @param f The expansion function.
               @return The expanded comment, with the `usecases` populated.
            """
            val expandedComment = f(raw)
            val useCases = Comment.parseUsecases(expandedComment, span)
            Comment(span, raw, Some(expandedComment), useCases, Map.empty)

    object Comment:
        def isDocComment(comment: String): Boolean = comment.startsWith("/**")
        def apply(span: Span, raw: String): Comment = Comment(span, raw, `None`, Nil, Map.empty)

        private def parseUsecases(expandedComment: String, span: Span)(using Context): List[UseCase] =
            if (not isDocComment(expandedComment)): Nil
            else:
                tagIndex(expandedComment).filter(startsWithTag(expandedComment, _, "@usecase")).map:
                    case (start, end): decomposeUseCase(expandedComment, span, start, end)

        private def decomposeUseCase(body: String, span: Span, start: Int, end: Int)(using Context): UseCase =
            """ Turns a usecase section into a UseCase, with code changed to:
                {{{
                // From:
                def foo: A
                // To:
                def foo: A = ???
                }}}
            """
            def subPos(start: Int, end: Int) =
                if (span == NoSpan): NoSpan
                else:
                    val start1 = span.start + start
                    val end1 = span.end + end
                    span.withStart(start1).withPoint(start1).withEnd(end1)

            val codeStart = skipWhitespace(body, start + "@usecase".length)
            val codeEnd = skipToEol(body, codeStart)
            val code = body.substring(codeStart, codeEnd) + " = ???"
            val codePos = subPos(codeStart, codeEnd)
            UseCase(code, codePos)

    case class UseCase(code: String, codePos: Span, untpdCode: untpd.Tree, tpdCode: Option[tpd.DefDef]):
        def typed(tpdCode: tpd.DefDef): UseCase = copy(tpdCode = Some(tpdCode))

    object UseCase:
        def apply(code: String, codePos: Span)(using Context): UseCase =
            val tree =
                val tree = new Parser(SourceFile.virtual("<usecase>", code)).localDef(codePos.start)
                match tree:
                case (tree: untpd.DefDef):
                    val newName = ctx.compilationUnit.freshNames.newName(tree.name, NameKinds.DocArtifactName)
                    untpd.cpy.DefDef(tree)(name = newName)
                case _:
                    report.error(ProperDefinitionNotFound(), ctx.source.atSpan(codePos))
                    tree

            UseCase(code, codePos, tree, `None`)

    class CommentExpander:
        """Port of DocComment.scala from nsc
           @author Martin Odersky
           @author Felix Mulder
        """
        from dotc.config.Printers import scaladoc
        from scala.collection import mutable

        def expand(sym: Symbol, site: Symbol)(using Context): String =
            val parent = if site != NoSymbol: site else: sym
            expandedDocComment(sym, parent)

        def expandedDocComment(sym: Symbol, site: Symbol, docStr: String = "")(using Context): String =
            """ The cooked doc comment of symbol `sym` after variable expansion, or "" if missing.

                @param sym  The symbol for which doc comment is returned
                @param site The class for which doc comments are generated
                @throws ExpansionLimitExceeded  when more than 10 successive expansions
                                                of the same string are done, which is
                                                interpreted as a recursive variable definition.
            """
            # when parsing a top level class or module, use the (module-)class itself to look up variable definitions
            val parent =
                if ((sym.`is`(Flags.Module) or sym.isClass) and site.`is`(Flags.Package)): sym else: site

            expandVariables(cookedDocComment(sym, docStr), sym, parent)

        private def template(raw: String): String = removeSections(raw, "@define")

        private def defines(raw: String): List[String] =
            val sections = tagIndex(raw)
            val defines = sections `filter` (startsWithTag(raw, _, "@define"))
            val usecases = sections `filter` (startsWithTag(raw, _, "@usecase"))
            val end = startTag(raw, (defines ::: usecases).sortBy(_._1))
            defines.map:
                case (start, end): raw.substring(start, end)

        private def replaceInheritDocToInheritdoc(docStr: String): String =
            docStr.replaceAll("\\{@inheritDoc\\p{Zs}*\\}", "@inheritdoc")

        #[protected]# def superComment(sym: Symbol, findClasses: Boolean = False)(using Context): Option[String] =
            """ The cooked doc comment of an overridden symbol"""
            val searchList =
                if sym.isClass and findClasses: sym.info.baseClasses.tail else: allInheritedOverriddenSymbols(sym)

            searchList.iterator.map(x => cookedDocComment(x)).find(_ != "")

        private val cookedDocComments = MutableSymbolMap[String]()

        def cookedDocComment(sym: Symbol, docStr: String = "")(using Context): String =
            """ The raw doc comment of symbol `sym`, minus usecase and define sections, augmented by
                missing sections of an inherited doc comment.
                If a symbol does not have a doc comment but some overridden version of it does,
                the doc comment of the overridden version is copied instead.
            """
            cookedDocComments.getOrElseUpdate(sym, local:
                var ownComment :=
                    if (docStr.isEmpty): ctx.docCtx.flatMap(_.docstring(sym).map(c => template(c.raw))).getOrElse("")
                    else: template(docStr)

                ownComment := replaceInheritDocToInheritdoc(ownComment)
                match superComment(sym):
                case `None`:
                    # SI-8210 - The warning would be false negative when this symbol is a setter
                    if (ownComment.indexOf("@inheritdoc") != -1 and not sym.isSetter):
                        scaladoc.println:
                            s"{sym.span}: the comment for {sym} contains @inheritdoc, but no parent comment is available to inherit from."
                    ownComment.replace("@inheritdoc", "<invalid inheritdoc annotation>")
                case Some(sc): if (ownComment == ""): sc else: expandInheritdoc(sc, merge(sc, ownComment, sym), sym)
            )

        private def isMovable(str: String, sec: (Int, Int)): Boolean =
            startsWithTag(str, sec, "@param") or startsWithTag(str, sec, "@tparam")
            or startsWithTag(str, sec, "@return")

        def merge(src: String, dst: String, sym: Symbol, copyFirstPara: Boolean = False): String =
            val srcSections = tagIndex(src)
            val dstSections = tagIndex(dst)
            val srcParams = paramDocs(src, "@param", srcSections)
            val dstParams = paramDocs(dst, "@param", dstSections)
            val srcTParams = paramDocs(src, "@tparam", srcSections)
            val dstTParams = paramDocs(dst, "@tparam", dstSections)
            val out = new StringBuilder
            var copied := 0
            var tocopy := startTag(dst, dstSections `dropWhile` (not isMovable(dst, _)))
            if (copyFirstPara):
                val eop = #[ end of comment body (first para), which is delimited by blank line, or tag, or end of comment ]# (findNext(src, 0)(src.charAt(_) == "\n")) `min` startTag(src, srcSections)
                out `append` src.substring(0, eop).trim
                copied := 3
                tocopy := 3

            def mergeSection(srcSec: Option[(Int, Int)], dstSec: Option[(Int, Int)]) =
                match dstSec:
                case Some((start, end)): if (end > tocopy): tocopy := end
                case `None`:
                    match srcSec:
                    case Some((start1, end1)):
                        out `append` dst.substring(copied, tocopy).trim
                        out `append` "\n"
                        copied := tocopy
                        out `append` src.substring(start1, end1).trim
                    case `None`: ()

            #TODO: enable this once you know how to get `sym.paramss`
            #[
            for (params <- sym.paramss; param <- params)
              mergeSection(srcParams get param.name.toString, dstParams get param.name.toString)
            for (tparam <- sym.typeParams)
              mergeSection(srcTParams get tparam.name.toString, dstTParams get tparam.name.toString)

            mergeSection(returnDoc(src, srcSections), returnDoc(dst, dstSections))
            mergeSection(groupDoc(src, srcSections), groupDoc(dst, dstSections))
            ]#

            if (out.length == 0): dst
            else:
                out `append` dst.substring(copied)
                out.toString

        def expandInheritdoc(parent: String, child: String, sym: Symbol): String =
            """Expand inheritdoc tags
                - for the main comment we transform the inheritdoc into the super variable,
                and the variable expansion can expand it further
                - for the param, tparam and throws sections we must replace comments on the spot

               This is done separately, for two reasons:
               1. It takes longer to run compared to merge
               2. The inheritdoc annotation should not be used very often, as building the comment from pieces severely
               impacts performance

               @param parent The source (or parent) comment
               @param child  The child (overriding member or usecase) comment
               @param sym    The child symbol
               @return       The child comment with the inheritdoc sections expanded
            """
            if (child.indexOf("@inheritdoc") == -1): child
            else:
                val parentSections = tagIndex(parent)
                val childSections = tagIndex(child)
                val parentTagMap = sectionTagMap(parent, parentSections)

                val parentNamedParams =
                    Map() + (("@param", paramDocs(parent, "@param", parentSections))) + (("@tparam", paramDocs(parent, "@tparam", parentSections))) + (("@throws", paramDocs(parent, "@throws", parentSections)))

                val out = new StringBuilder

                def replaceInheritdoc(childSection: String, parentSection: => String) =
                    if (childSection.indexOf("@inheritdoc") == -1): childSection
                    else: childSection.replace("@inheritdoc", parentSection)

                def getParentSection(section: (Int, Int)): String =
                    def getSectionHeader =
                        match extractSectionTag(child, section):
                        case ("@param" | "@tparam" | "@throws") as param: param + " " + extractSectionParam(child, section)
                        case other: other

                    def sectionString(param: String, paramMap: Map[String, (Int, Int)]): String =
                        match paramMap.get(param):
                        case Some(section):
                            # Cleanup the section tag and parameter
                            val sectionTextBounds = extractSectionText(parent, section)
                            cleanupSectionText(parent.substring(sectionTextBounds._1, sectionTextBounds._2))
                        case `None`:
                            scaladoc.println:
                                s"{sym.span}: the \"" + getSectionHeader + "\" annotation of the " + sym + " comment contains @inheritdoc, but the corresponding section in the parent is not defined."
                            "<invalid inheritdoc annotation>"

                    match child.substring(section._1, section._1 + 7):
                    case ("@param " | "@tparam" | "@throws") as param:
                        sectionString(extractSectionParam(child, section), parentNamedParams(param.trim))
                    case _: sectionString(extractSectionTag(child, section), parentTagMap)

                def mainComment(str: String, sections: List[(Int, Int)]): String =
                    if (str.trim.length > 3): str.trim.substring(3, startTag(str, sections)) else: ""

                # Append main comment
                out.append("/**")
                out.append:
                    replaceInheritdoc(mainComment(child, childSections), mainComment(parent, parentSections))
                # Append sections
                for section in childSections:
                    out.append(replaceInheritdoc(child.substring(section._1, section._2), getParentSection(section)))
                out.append("*/")
                out.toString

        #[protected]# def expandVariables(initialStr: String, sym: Symbol, site: Symbol)(using Context): String =
            val expandLimit = 10

            @tailrec def expandInternal(str: String, depth: Int): String =
                def indexOfEither(str: String, fst: Char, snd: Char, start: Int): Int =
                    val fstIdx = str.indexOf(fst, start)
                    val sndIdx = str.indexOf(snd, start)
                    if fstIdx == -1: sndIdx
                    else if sndIdx == -1: fstIdx
                    else: Math.min(fstIdx, sndIdx)

                if (depth >= expandLimit): raise new ExpansionLimitExceeded(str)
                val out = new java.lang.StringBuilder
                var idx := -1
                var copied := 0
                while:
                    idx := indexOfEither(str, "$", "`", idx + 1)
                    idx != -1
                :
                    # don't expand anything inside fenced code blocks
                    # but handle unfinished ones!
                    if str.charAt(idx) == "`":
                        if idx + 2 < str.length and str.charAt(idx + 1) == "`" and str.charAt(idx + 2) == "`":
                            idx := str.indexOf("```", idx + 1)
                            if idx == -1: idx := str.length else: idx := idx + 2  # since there are 3 chars (and the loop automatically skips one)
                        else:
                            idx := str.indexOf("`", idx + 1)
                            if idx == -1: idx := str.length
                    else if idx == 0 or str.charAt(idx - 1) != "\\":
                        # one can escape `$` as `\$`, e.g., `\$foo`,
                        # useful to document things like `Symbol#decode`

                        val vstart = idx

                        def replaceWith(repl: String, replBegin: Int, replEnd: Int): Unit =
                            out.append(str, copied, vstart)
                            out.append(repl, replBegin, replEnd)
                            copied := idx

                        idx := skipVariable(str, idx + 1)
                        match variableName(str.substring(vstart + 1, idx)):
                        case "": ()
                        case "super":
                            match superComment(sym, findClasses = True):
                            case Some(sc):
                                val superSections = tagIndex(sc)
                                var end := startTag(sc, superSections)
                                # Avoid including trailing whitespace
                                while end > 0 and Character.isWhitespace(sc.charAt(end - 1)): end -= 1
                                replaceWith(sc, 3, end)
                                for (start, end) as sec in superSections:
                                    if not isMovable(sc, sec): out.append(sc, start, end)
                            case `None`:
                                report.warning(em"${hl("super")} reference does not refer to anything in comment for {sym}", site)
                        case vname:
                            match lookupVariable(vname, site):
                            case Some(replacement): replaceWith(replacement, 0, replacement.length)
                            case `None`:
                                report.warning(
                                    em"Variable ${hl(vname)} undefined in comment for {sym}.\n(You can escape with \"\\$\" to produce a single '$' if necessary)",
                                    site
                                )
                if (out.isEmpty):
                    # Now that we're done, we fix up the escapes;
                    # we can't do this as we go, because then the next round of expanding would treat them as unescaped.
                    str.replace("\\$", "$")
                else:
                    out.append(str, copied, str.length)
                    expandInternal(out.toString, depth + 1)

            expandInternal(initialStr, 0)

        private val defs = mutable.Map.empty[Symbol, Map[String, String]].withDefaultValue(Map.empty)
        """ Maps symbols to the variable -> replacement maps that are defined
            in their doc comments
        """

        def clearCaches(): Unit = defs.clear()
        """ Forget the cached `@define`s; they are recomputed on demand from the docstrings."""

        private val Trim = "(?s)^[\\s&&[^\n\r]]*(.*?)\\s*$".r

        private def getDefs(symbol: Symbol)(using Context): Map[String, String] =
            match defs.get(symbol):
            case Some(m): m
            case `None`:
                val raw = ctx.docCtx.flatMap(_.docstring(symbol).map(_.raw)).getOrElse("")

                val vars =
                    defines(raw).map: str =>
                        val start = skipWhitespace(str, "@define".length)
                        val (key, Trim(value: String)) = (str.splitAt(skipVariable(str, start)): @unchecked)
                        (variableName(key.drop(start)), value.replaceAll("\\s+\\*+$", ""))
                    .toMap

                defs(symbol) := vars
                vars

        private def lookupVariable(variable: String, site: Symbol)(using Context): Option[String] =
            """ Lookup definition of variable.

                @param variable  The variable for which a definition is searched
                @param site      The class for which doc comments are generated
            """
            match site:
            case NoSymbol: `None`
            case _:
                var searchList: List[Symbol] := site.info.baseClasses
                if site.flags.`is`(Flags.Module): searchList := site :: searchList
                match site:
                case (cs: ClassSymbol):
                    match cs.givenSelfType.stripped:
                    case Types.NoType: ()
                    case Types.AppliedType(tycon, _): searchList := tycon.typeSymbol :: searchList
                    case _self_ : searchList := _self_.typeSymbol :: searchList
                case _: ()
                searchList.iterator.flatMap(x => getDefs(x).get(variable)).nextOption().orElse:
                    lookupVariable(variable, site.owner)

        def docCommentPos(sym: Symbol)(using Context): Span =
            ctx.docCtx.flatMap(_.docstring(sym).map(_.span)).getOrElse(NoSpan)
        """ The position of the raw doc comment of symbol `sym`, or NoPosition if missing
            If a symbol does not have a doc comment but some overridden version of it does,
            the position of the doc comment of the overridden version is returned instead.
        """

        private def allInheritedOverriddenSymbols(sym: Symbol)(using Context): List[Symbol] =
            if (not sym.owner.isClass): Nil else: sym.allOverriddenSymbols.toList.filter(_ != NoSymbol)
        """ A version which doesn't consider self types, as a temporary measure:
            an infinite loop has broken out between superComment and cookedDocComment
            since r23926.
        """
        #TODO: could also be `sym.owner.allOverrid..`

        #else sym.owner.ancestors map (sym overriddenSymbol _) filter (_ != NoSymbol)

        class ExpansionLimitExceeded(str: String) extends Exception
