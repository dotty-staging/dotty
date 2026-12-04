# package dotty.tools
# package dotc
# package printing
from .org.junit import Test
from .org.junit.Assume import assumeTrue
from java.nio.file import Files, Path, Paths
from scala.io import Codec
from scala.jdk.CollectionConverters import *
from .core.Contexts import *
from .core.Comments import Comment
from .util import SourceFile
from .ast import untpd
from .reporting import Diagnostic, StoreReporter
from .io import Directory, PlainDirectory, PlainFile

class ScalaToMagicConversion extends DottyTest:
    """ Translations of large sets of Scala sources to Magic, which report the sources
        that are not translated completely or whose translations do not parse as Magic.
        These are not regular tests: they run only if the system property `dotty.tomagic`
        selects them, which is what the sbt commands `tomagic-tests` and `tomagic-compiler` do.

        A source `Foo.scala` that defines a class or object `Foo` and other top-level
        definitions is split into several Magic sources, see `ScalaSourceSplitter`.

        For every source, the report has a line for each of the following:
         - `CRASH`: the translation threw an exception
         - `UNTRANSLATABLE`: the translation has untranslatable parts in `{{<...>}}`
         - `FAIL`: the translation does not parse as Magic
         - `LOST`, `DUP`: a comment of the source seems to be missing in the translation,
           or to appear more often. These lines are printed only if the system property
           `dotty.tomagic.verbose` is set, as in `sbt "tomagic-tests -Ddotty.tomagic.verbose=true"`.
           The check is a heuristic with false positives, for instance for comments that
           repeat code that is translated.
        The report ends with a summary of the counts.
    """
    private def selected(name: String): Boolean = System.getProperty("dotty.tomagic") == name
    private val verbose = System.getProperty("dotty.tomagic.verbose") != None

    @Test def tests: Unit =
        """ Translate the files in `tests/pos` and `tests/run`, writing the translation of
            a file `tests/pos/f.scala` to `out/magic/tests/pos/f.mc`
        """
        assumeTrue(selected("tests"))

        paths =
            [file.jpath for dir in List("tests/pos", "tests/run") for file in Directory(dir).files.filter(_.name.endsWith(".scala")).toList.sortBy(_.name)]

        outRoot = Paths.get("out/magic")
        convert(
            paths,
            (path, _) => outRoot.resolve(path.toString.stripSuffix(".scala") + ".mc"),
            crossSource = False
        )
        println(s"translations written to {outRoot}")

    @Test def compiler: Unit =
        """ Translate the sources of the compiler in `compiler/src/dotty` and its tests in
            `compiler/test/dotty`, writing the translations to `magic-compiler/src/dotty` and
            `magic-compiler/test/dotty`, the sources of the projects `magic-compiler` and
            `magic-compiler-bootstrapped`. The sources and the tests are translated together,
            so that references of the tests to definitions that move are redirected, and that
            classes and members that the tests extend or override are `open`. Since Magic
            derives the package of a source from its directory, the translation of a source goes
            to the directory of its package, which for some sources differs from the directory
            of the source. Translations from an earlier run are deleted first, so that none of
            them is left over.
        """
        assumeTrue(selected("compiler"))

        roots =
            List(
                (Paths.get("compiler/src/dotty"), Paths.get("magic-compiler/src/dotty")),
                (Paths.get("compiler/test/dotty"), Paths.get("magic-compiler/test/dotty"))
            )

        paths =
            [path for (srcRoot, _) in roots for path in Files.walk(srcRoot).iterator.asScala.filter(_.toString.endsWith(".scala")).toList.sortBy(_.toString)]

        for (_, outRoot) in roots:
            if Files.exists(outRoot):
                Files.walk(outRoot).iterator.asScala.filter(_.toString.endsWith(".mc")).toList.foreach(Files.delete)
        ctx := ctx.fresh.setSetting(ctx.settings.language, Nil)  # the compiler uses no language imports

        def out(path: Path, pkg: List[String]): Path =
            name = path.getFileName.toString.stripSuffix(".scala") + ".mc"
            val (srcRoot, outRoot) = roots.find((srcRoot, _) => path.startsWith(srcRoot)).get
            match pkg:
            case "dotty" :: subPkg: subPkg.foldLeft(outRoot)(_.resolve(_)).resolve(name)
            case _: outRoot.resolve(srcRoot.relativize(path).resolveSibling(name).toString)

        convert(paths, out, crossSource = True)
        for (_, outRoot) in roots:
            addPackageFiles(outRoot)
            println(s"translations written to {outRoot}")

    private def addPackageFiles(root: Path): Unit =
        """ Make `root` and all directories below it Magic packages, by adding a `package.mc`
            file to each directory that has none, which is any directory whose Scala sources
            have no `package.scala`. Magic derives the package of a source from the directories
            that have a `package.mc` file, up to the outermost one, the root of the project,
            whose name is not part of the package. So the parent of `root` gets a `package.mc`
            file as well, which makes the package of `root/a/b/C.mc` be `root.a.b`.
        """
        dirs = Files.walk(root).iterator.asScala.filter(Files.isDirectory(_)).toList
        for dir in root.toAbsolutePath.getParent :: dirs:
            file = dir.resolve("package.mc")
            if not Files.exists(file): Files.writeString(file, "# Marks this directory as a Magic package\n")

    private enum Result:
        """ The outcome of translating a source. A translation consists of the texts of
            the parts of the source, see `ScalaSourceSplitter`, each with its name.
        """
        case Translated(parts: List[(String, String)], comments: List[Comment], pkg: List[String])
        case Skipped(msg: String)
        case Crashed(ex: Throwable)

    private case class Parsed(name: String, tree: untpd.Tree, comments: List[Comment], pkg: List[String], parseCtx: Context)
    """ A parsed Scala source `name.scala`, with the context it was parsed in"""

    private def parse(path: Path): Parsed | Result =
        source = SourceFile(PlainFile(io.File(path)), PlainDirectory(Directory(".")), Codec.UTF8)
        reporter = StoreReporter(None)
        parseCtx = ctx.fresh.setReporter(reporter).setCompilationUnit(CompilationUnit(source))
        inContext(parseCtx):
            try:
                parser = parsing.Parsers.Parser(source)
                tree = parser.parse()
                if reporter.hasErrors:
                    Result.Skipped(reporter.removeBufferedMessages.head.message.linesIterator.next())
                else:
                    name = path.getFileName.toString.stripSuffix(".scala")
                    Parsed(name, tree, parser.`in`.comments, packageOf(tree), parseCtx)
            except (Exception | StackOverflowError) as ex: Result.Crashed(ex)

    private def movedDefinitions(srcs: List[Parsed]): ScalaSourceSplitter.Moved =
        """ The definitions of the sources `srcs` that end up in another object in the
            translation, see `ScalaSourceSplitter.movedDefs`
        """
        moves =
            [(src.pkg, defName, move) for src in srcs for (defName, move) in ScalaSourceSplitter.movedDefs(src.name, src.tree)(using src.parseCtx)]

        moves.groupBy(_._1).view.mapValues(_.map((_, defName, move) => (defName, move)).toMap).toMap

    private case class Prepared(src: Parsed, parts: List[ScalaSourceSplitter.Part])
    """ A source `src` that is ready to be printed, as the parts it is split into"""

    private def prepare(src: Parsed, moved: ScalaSourceSplitter.Moved, members: ScalaSourceSplitter.Members, crossSource: Boolean): Prepared | Result =
        """ Prepare `src` for printing, redirecting its references to the definitions in
            `moved`, where `members` gives the members of the packages and objects of all
            sources, and splitting it into parts. If `crossSource` is set, a package object
            in a source `package.scala` is unwrapped, see `unwrapPackageObject`.
        """
        inContext(src.parseCtx):
            try:
                tree0 = ScalaSourceSplitter.withMovedReferences(src.name, src.tree, moved, members)
                tree = if crossSource and src.name == "package": unwrapPackageObject(tree0) else: tree0
                Prepared(src, ScalaSourceSplitter.split(src.name, tree, src.comments))
            except (Exception | StackOverflowError) as ex: Result.Crashed(ex)

    private def translate(path: Path, prepared: Prepared, extensions: PartKey => MagicPrinter.Extensions): Result =
        """ Translate the parts of `prepared`, where `extensions` gives what is known about
            the extensions and overrides in the other parts
        """
        src = prepared.src
        inContext(src.parseCtx):
            try:
                scalaPrinter = RefinedPrinter(ctx.fresh.setSetting(ctx.settings.color, "never"))

                parts =
                    [(part.name, MagicPrinter(scalaPrinter, fromScala = True, part.comments, extensions((path, part.name))).toText(part.tree).mkString()) for part in prepared.parts]

                Result.Translated(parts, src.comments, src.pkg)
            except (Exception | StackOverflowError) as ex: Result.Crashed(ex)

    private def extensionNames(tree: untpd.Tree)(using Context): (Set[String], Set[String]) =
        """ The names of the classes that `tree` extends, in class definitions and in
            instance creations with a template, and the names of the members that it
            defines with `override`
        """
        from .untpd import *

        def parentName(parent: Tree): Option[String] =
            match parent:
            case Apply(fn, _): parentName(fn)
            case TypeApply(fn, _): parentName(fn)
            case Select(New(tpt), core.StdNames.nme.CONSTRUCTOR): parentName(tpt)
            case New(tpt): parentName(tpt)
            case AppliedTypeTree(tpt, _): parentName(tpt)
            case Annotated(tpt, _): parentName(tpt)
            case Parens(t): parentName(t)
            case Ident(name): Some(name.toString)
            case Select(_, name): Some(name.toString)
            case _: `None`

        extended = collection.mutable.Set[String]()
        overridden = collection.mutable.Set[String]()

        collect =
            new UntypedTreeTraverser:
                def traverse(tree: Tree)(using Context): Unit =
                    match tree:
                    case (impl: Template): extended ++= impl.parents.flatMap(parentName)
                    case (mdef: ValOrDefDef) if mdef.mods.`is`(core.Flags.Override): overridden += mdef.name.toString
                    case _: ()
                    traverseChildren(tree)

        collect.traverse(tree)
        (extended.toSet, overridden.toSet)

    private type PartKey = (Path, String)
    """ A part of a source, given by the path of the source and the name of the part"""

    private def extensionsOf(prepared: List[(Path, Prepared)]): PartKey => MagicPrinter.Extensions =
        """ For each part of the sources `prepared`, given by its key, what is known about the
            extensions and overrides in the other parts. A class is extended elsewhere if another
            part extends a class with its name, and a member is overridden elsewhere if another
            part overrides a member with its name. Since parts are compilation units of their own,
            the parts of the same source count as other parts.
        """
        names =
            [((path, part.name), extensionNames(part.tree)(using p.src.parseCtx)) for (path, p) in prepared for part in p.parts]

        def partsWith(select: ((Set[String], Set[String])) => Set[String]): Map[String, Set[PartKey]] =
            names.flatMap((key, ns) => select(ns).map(x => (x, key))).groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap

        extendedIn = partsWith(_._1)
        overriddenIn = partsWith(_._2)
        key => MagicPrinter.Extensions(
            name => extendedIn.getOrElse(name, Set.empty).exists(_ != key),
            name => overriddenIn.getOrElse(name, Set.empty).exists(_ != key)
        )

    private def unwrapPackageObject(tree: untpd.Tree)(using Context): untpd.Tree =
        """ `tree` with a package object `p` in a package clause replaced by a nested package
            clause `p` with the statements of the object. The translation of a source
            `package.scala` with a package object goes to the file `package.mc` in the directory
            of the package of the object, and Magic makes the top-level definitions of a file
            `package.mc` members of the package of its directory.
        """
        match tree:
        case untpd.PackageDef(pid, stats) as tree:
            untpd.cpy.PackageDef(tree)(pid, local:
                stats.map:
                    case (mdef: untpd.ModuleDef) if mdef.mods.`is`(core.Flags.Package) and mdef.impl.parents.isEmpty:
                        untpd.PackageDef(untpd.Ident(mdef.name), mdef.impl.body).withSpan(mdef.span)
                    case stat: unwrapPackageObject(stat)
            )
        case _: tree

    private def packageOf(tree: untpd.Tree)(using Context): List[String] =
        """ The names of the package of the source with tree `tree`: the package of its
            nested package clauses, as in `package a.b; package c`, or Nil if it has none.
            A source with a package object `p` is in the package `p` of that object.
        """
        def names(pid: untpd.Tree): List[String] =
            match pid:
            case untpd.Ident(name): name.toString :: Nil
            case untpd.Select(qual, name): names(qual) :+ name.toString
            case _: Nil

        match tree:
        case untpd.PackageDef(pid, stats):
            inner =
                match stats.filterNot(_.isInstanceOf[untpd.ImportOrExport]):
                case (inner: untpd.PackageDef) :: Nil: packageOf(inner)
                case defs:
                    defs.collectFirst:
                        case (mdef: untpd.ModuleDef) if mdef.mods.`is`(core.Flags.Package): mdef.name.toString
                    .toList

            names(pid) ++ inner
        case _: Nil

    private def magicErrors(name: String, text: String): List[Diagnostic] =
        """ The errors when parsing `text` as Magic"""
        reporter = StoreReporter(None)
        source = SourceFile.virtual(name, text)
        parseCtx = ctx.fresh.setReporter(reporter).setCompilationUnit(CompilationUnit(source))
        try: magic.Parsers.Parser(source)(using parseCtx).parse()
        except AssertionError as ex: println(s"PARSECRASH: {name}: {ex}")
        reporter.removeBufferedMessages.filter(_.isInstanceOf[Diagnostic.Error])

    private def checkComments(path: Path, text: String, comments: List[Comment]): Unit =
        """ Report the comments of `sourceText` that are missing in `text` or appear more often"""
        sourceText = Files.readString(path)
        def count(s: String, part: String) = s.sliding(part.length).count(_ == part)
        for c in comments:
            if not c.raw.startsWith("/**"):
                for #[ docstrings are reformatted ]# part in c.raw.stripPrefix("//").stripPrefix("/*").stripSuffix("*/").linesIterator.map(_.trim).find(_.length >= 8):
                    val (inSource, inText) = (count(sourceText, part), count(text, part))
                    if inText < inSource: println(s"LOST: {path}: {part}")
                    else if inText > inSource: println(s"DUP: {path}: {part}")

    # Translate the sources at `paths`, writing each translation to the path given by
    #  `out` for the source path and its package, and the other parts of a split source
    #  next to it, and report the results. If `crossSource` is set, the sources are
    #  parts of one program, so their references to definitions that end up in another
    #  object in the translation of another source are redirected to that object.

    private val mentionsUntranslatableMarkers =
        Set("MagicPrinter", "MagicPrinterTest", "ScalaToMagicConversion", "ParallelTesting")
    """ The names of sources whose translations contain the markers `{{<` and `>}}` of
        untranslatable parts in strings and comments, but have no untranslatable parts.
        The `UNTRANSLATABLE` line is not printed for them.
    """

    private def convert(paths: List[Path], out: (Path, List[String]) => Path, crossSource: Boolean): Unit =
        var clean := 0
        var untranslatable := 0
        var failed := 0
        var skipped := 0
        var crashed := 0
        var split := 0
        parsed = paths.map(path => (path, parse(path)))

        srcs =
            parsed.collect:
                case (_, src: Parsed): src

        moved = if crossSource: movedDefinitions(srcs) else: Map.empty

        members =
            if crossSource:
                srcs.flatMap(src => ScalaSourceSplitter.membersIn(src.tree)(using src.parseCtx)).groupMapReduce(_._1)(_._2):
                    _ ++ _
            else: Map.empty

        prepared =
            parsed.map: (path, parsedOrResult) =>
                (path, local:
                    match parsedOrResult:
                    case (src: Parsed): prepare(src, moved, members, crossSource)
                    case (result: Result): result
                )

        extensions =
            if crossSource:
                extensionsOf:
                    prepared.collect:
                        case (path, p: Prepared): (path, p)
            else: (_: PartKey) => MagicPrinter.Extensions.unknown

        for (path, preparedOrResult) in prepared:
            result =
                match preparedOrResult:
                case (p: Prepared): translate(path, p, extensions)
                case (result: Result): result

            match result:
            case Result.Skipped(msg):
                skipped += 1
                println(s"SKIP: {path}: {msg}")
            case Result.Crashed(ex):
                crashed += 1
                println(s"CRASH: {path}: {ex}")
            case Result.Translated(parts, comments, pkg):
                outPath = out(path, pkg)
                Files.createDirectories(outPath.getParent)
                if parts.length > 1: split += 1
                var isClean := True
                for (partName, text) in parts:
                    name = partName + ".mc"
                    partPath = outPath.resolveSibling(name)
                    # `getBytes` replaces unpaired surrogates, which some tests contain, by `?`
                    Files.write(partPath, (text + "\n").getBytes(java.nio.charset.StandardCharsets.UTF_8))
                    if text.contains("{{<") and not mentionsUntranslatableMarkers.contains(partName):
                        isClean := False
                        println(s"UNTRANSLATABLE: {partPath}: {text.linesIterator.count(_.contains("{{<"))} lines")
                    else:
                        errors = magicErrors(name, text + "\n")
                        if errors.nonEmpty:
                            isClean := False
                            line = errors.head.pos.line
                            println(s"FAIL: {partPath}: {errors.head.message.linesIterator.next()} at line {line + 1}")
                            println(s"    | {text.linesIterator.drop(line).nextOption().getOrElse("")}")
                if verbose: checkComments(path, parts.map(_._2).mkString("\n"), comments)
                if isClean: clean += 1
                else if parts.exists(_._2.contains("{{<")): untranslatable += 1
                else: failed += 1
        println:
            s"files {paths.length}, clean {clean}, untranslatable {untranslatable}, " + s"reparse failures {failed}, skipped {skipped}, crashes {crashed}, split {split}"
end ScalaToMagicConversion
